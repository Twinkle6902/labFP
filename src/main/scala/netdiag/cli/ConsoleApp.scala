package netdiag.cli

import java.io.{BufferedReader, PrintStream}
import java.nio.file.{Path, Paths}
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import netdiag.effect.IO
import netdiag.analysis.{ConclusionEngine, SessionComparer}
import netdiag.app.DiagnosticService
import netdiag.check.*
import netdiag.config.*
import netdiag.error.{AppError, ConfigError, ConfigIssue, HistoryError}
import netdiag.log.Logger
import netdiag.model.*
import netdiag.process.{CommandRunner, ToolReport}
import netdiag.report.HistoryStore

class ConsoleApp private (
    initialConfig: AppConfig, initialProfile: Profile, configPath: Path,
    runner: CommandRunner, logger: Logger, input: BufferedReader, output: PrintStream
):
  private val timeFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.systemDefault())
  private var config = initialConfig
  private var profile = initialProfile
  private var history = new HistoryStore(resolvePath(config.historyFile), logger)
  private var lastSession: Option[DiagnosticSession] = None
  private var lastChecks: Option[DiagnosticChecks] = None
  private var tools = ToolReport(Nil)

  def run(): IO[Unit] =
    for
      available <- ToolAvailabilityCheck.run(logger)
      _ <- IO.delay { tools = available }
      _ <- sayAll(List("Диагностика сетевого подключения.", s"Текущий профиль: ${profile.name}",
        "Введите help для списка команд.", ""))
      _ <- IO.loop(step)
      _ <- log("Работа приложения завершена")
    yield ()

  private def step: IO[Boolean] = ask("> ").flatMap {
    case None => IO.pure(false)
    case Some(line) => CommandInterpreter.parse(line) match
      case Left(error) => log("Команда пользователя: ошибка разбора")
        .flatMap(_ => sayAll(error.describe.map("Ошибка: " + _))).map(_ => true)
      case Right(None) => IO.pure(true)
      case Right(Some(command)) => log(s"Команда пользователя: ${command.label}").flatMap { _ =>
        if command == Command.Exit then IO.pure(false)
        else execute(command).map(_ => true)
      }
  }

  def execute(command: Command): IO[Unit] = IO.defer {
    command match
      case Command.Profiles => sayAll("Профили:" :: config.profileNames.flatMap { name =>
        config.profiles(name).describe ++ List(if name == profile.name then " (текущий)" else "", "")
      })
      case Command.SelectProfile(name) => config.findProfile(name) match
        case None => missingProfile(name)
        case Some(selected) => IO.delay { profile = selected }.flatMap(_ => say(s"Текущий профиль: $name"))
      case Command.Diagnose(name) =>
        name.flatMap(config.findProfile).orElse(if name.isEmpty then Some(profile) else None) match
          case None => missingProfile(name.getOrElse(""))
          case Some(selected) => diagnose(selected)
      case Command.Ping(target) => resolveTarget(target).flatMap {
        case None => sayAll(List("Не удалось определить адрес шлюза.", "Укажите адрес явно или выполните полную диагностику: diagnose"))
        case Some(address) =>
          val kind = if isGatewayKeyword(target) then CheckType.GatewayPing else CheckType.ExternalPing
          single(new PingCheck(runner, logger).run(kind, address, profile, tools))
      }
      case Command.Dns(name) => single(new DnsCheck(runner, logger).run(name, tools))
      case Command.Http(url) =>
        if !Format.isHttpUrl(url) then say(s"Адрес '$url' должен начинаться с http:// или https://")
        else single(new HttpCheck(runner, logger).run(url, profile.thresholds.warningHttpTimeMilliseconds, tools))
      case Command.Trace(target) => single(new TraceCheck(runner, logger).run(target, profile, tools))
      case Command.Results => lastChecks match
        case None => say("Диагностика ещё не выполнялась. Введите: diagnose")
        case Some(checks) => say(s"Результаты последнего запуска (профиль: ${profile.name}):")
          .flatMap(_ => IO.traverse(checks.results)(showCheckResult))
          .flatMap(_ => sayAll(ConclusionEngine.build(checks, profile.thresholds).describe))
      case Command.History => history.load().flatMap {
        case Left(error) => historyError(error)
        case Right(Nil) => say("История пуста.")
        case Right(sessions) => sayAll("Сохранённые запуски:" :: sessions.reverse.map(session =>
          s"  №${session.id}  ${timeFormat.format(session.startedAt)}  профиль: ${session.profileName}  заключение: ${session.conclusion.title}"))
      }
      case Command.Compare(first, second) => compareSessions(first, second)
      case Command.Report => lastSession match
        case Some(session) => saveReport(session)
        case None => history.load().flatMap {
          case Left(error) => historyError(error).flatMap(_ => say("Нет данных для отчёта. Сначала выполните диагностику: diagnose"))
          case Right(sessions) => sessions.lastOption match
            case Some(session) => saveReport(session)
            case None => say("Нет данных для отчёта. Сначала выполните диагностику: diagnose")
        }
      case Command.Reload => reloadConfig()
      case Command.NewProfile => createProfile()
      case Command.Help => sayAll(CommandInterpreter.helpLines)
      case Command.Exit => IO.unit
  }

  private def diagnose(selected: Profile): IO[Unit] =
    for
      _ <- IO.delay { profile = selected }
      _ <- sayAll(List(s"Полная диагностика по профилю: ${selected.name}") ++ selected.describe ++ List("", "Проверка системных утилит:"))
      available <- ToolAvailabilityCheck.run(logger)
      _ <- IO.delay { tools = available }
      _ <- sayAll(available.describe ++ available.unavailableMessage)
      service = diagnosticService()
      result <- service.run(selected, available, showCheckResult)
      _ <- result match
        case Left(error) => sayAll(error.describe.map("Не удалось определить номер запуска: " + _))
        case Right(diagnosis) =>
          IO.delay {
            lastSession = Some(diagnosis.session)
            lastChecks = Some(diagnosis.checks)
          }.flatMap(_ => sayAll(List("") ++ diagnosis.conclusion.describe ++ diagnosis.session.allWarnings.map("Предупреждение: " + _)))
            .flatMap(_ => service.remember(diagnosis.session)).flatMap {
              case Left(error) => sayAll(error.describe.map("Не удалось сохранить результат: " + _))
              case Right(_) => say(s"Результат №${diagnosis.session.id} сохранён в историю.")
                .flatMap(_ => saveReport(diagnosis.session))
            }
    yield ()

    // service = diagnosticService()
    // result = service.run(selected, available, showCheckResult).
    // 
      
    IO.delay {profile = selected}.flatMap { _ =>
    sayAll( List(s"Полная диагностика по профилю: ${selected.name}") ++ selected.describe ++ List("", "Проверка системных утилит:"))
  }.flatMap { _ =>
    ToolAvailabilityCheck.run(logger)
  }.flatMap { available =>
    IO.delay {tools = available}.flatMap { _ =>
      sayAll(available.describe ++ available.unavailableMessage)
    }.flatMap { _ =>
      val service = diagnosticService()
      service.run(selected, available, showCheckResult).flatMap {
        case Left(error) =>
          sayAll(error.describe.map("Не удалось определить номер запуска: " + _))
        case Right(diagnosis) =>
          IO.delay {
            lastSession = Some(diagnosis.session)
            lastChecks = Some(diagnosis.checks)
          }.flatMap { _ =>
            sayAll(List("") ++ diagnosis.conclusion.describe ++ diagnosis.session.allWarnings.map("Предупреждение: " + _))
          }.flatMap { _ =>
            service.remember(diagnosis.session)
          }.flatMap {
            case Left(error) =>
              sayAll(error.describe.map("Не удалось сохранить результат: " + _))
            case Right(_) =>
              say( s"Результат №${diagnosis.session.id} сохранён в историю.").flatMap { _ =>
                saveReport(diagnosis.session)
              }
          }
      }
    }
  }.map(_ => ())

   
  private def single[A <: CheckResult](action: IO[A]): IO[Unit] =
    action.flatMap(result => showCheckResult(result).flatMap(_ => remember(result)))

  private def remember(result: CheckResult): IO[Unit] = IO.delay {
    lastChecks = Some(diagnosticService().withResult(lastChecks, tools, result))
  }

  private def compareSessions(first: Int, second: Int): IO[Unit] = history.load().flatMap {
    case Left(error) => historyError(error)
    case Right(sessions) => (sessions.find(_.id == first), sessions.find(_.id == second)) match
      case (Some(left), Some(right)) => sayAll(SessionComparer.compare(left, right).describe)
      case _ =>
        val ids = sessions.map(_.id)
        val missing = List(first, second).find(id => !ids.contains(id)).getOrElse(first)
        sayAll(HistoryError.SessionMissing(missing, ids).describe)
  }

  private def saveReport(session: DiagnosticSession): IO[Unit] =
    diagnosticService().writeReport(session).flatMap {
      case Right(path) => say(s"Отчёт сохранён: $path")
      case Left(error) => sayAll(error.describe.map("Не удалось сохранить отчёт: " + _))
    }

  private def reloadConfig(): IO[Unit] = ConfigLoader.reload(configPath).flatMap {
    case Left(error) => say(s"Не удалось перечитать конфигурацию: ${error.describe.mkString(" ")}")
    case Right(updated) =>
      val validation = ConfigValidator.validate(updated)
      if !validation.isValid then sayAll(List("Конфигурация прочитана, но содержит ошибки:") ++
        validation.errors.map(_.describe) ++ List("Прежняя конфигурация осталась в силе."))
      else IO.delay {
        config = updated
        history = new HistoryStore(resolvePath(config.historyFile), logger)
        profile = updated.findProfile(profile.name).orElse(ConsoleApp.firstProfileIn(updated)).getOrElse(profile)
      }.flatMap(_ => sayAll("Конфигурация перечитана из файла." :: validation.warnings.map(_.describe)))
  }

  private def createProfile(): IO[Unit] =
    // Синхронный диалог адаптера целиком откладывается до выполнения IO.
    IO.delay {
      def question(text: String): String =
        output.print(text)
        output.flush()
        Option(input.readLine()).getOrElse("")
      ProfileFactory.create(question, text => { output.println(text); output.flush() })
    }.flatMap {
      case Left(error) => sayAll("Профиль не создан:" :: error.describe)
      case Right(created) => ConfigLoader.reload(configPath).flatMap { loaded =>
        val updated = loaded.getOrElse(config).withProfile(created)
        ConfigLoader.save(configPath, updated).flatMap {
          case Left(error) => say(s"Не удалось сохранить профиль: ${error.describe.mkString(" ")}")
          case Right(_) => IO.delay { config = updated }
            .flatMap(_ => say(s"Профиль '${created.name}' сохранён в конфигурационном файле."))
        }
      }
    }

  private def resolveTarget(target: String): IO[Option[String]] = IO.defer {
    if !isGatewayKeyword(target) then IO.pure(Some(target.trim))
    else profile.gatewayAddress.orElse(lastChecks.flatMap(_.interfaceResult).flatMap(_.gateway)) match
      case Some(address) => IO.pure(Some(address))
      case None => new InterfaceCheck(runner, logger).run(profile, tools)
        .flatMap(result => remember(result).map(_ => result.gateway))
  }

  private def isGatewayKeyword(target: String): Boolean =
    Set("gateway", "шлюз", "gw").contains(target.trim.toLowerCase)

  private def ask(text: String): IO[Option[String]] = IO.delay {
    output.print(text)
    output.flush()
    Option(input.readLine())
  }
  private def say(text: String): IO[Unit] = IO.delay { output.println(text); output.flush() }
  private def sayAll(lines: List[String]): IO[Unit] = IO.traverse(lines)(say).map(_ => ())
  private def log(text: String): IO[Unit] = IO.delay(logger.info(text))
  private def showCheckResult(result: CheckResult): IO[Unit] =
    sayAll(List("", s"[${result.status.label}] ${result.checkType.label}: ${result.target}") ++
      result.describe ++ result.warnings.map("  ! " + _))
  private def missingProfile(name: String): IO[Unit] =
    say(s"Профиль '$name' не найден. Доступные профили: ${config.profileNames.mkString(", ")}")
  private def historyError(error: HistoryError): IO[Unit] = sayAll(error.describe.map("Не удалось прочитать историю: " + _))
  private def diagnosticService(): DiagnosticService =
    new DiagnosticService(runner, history, resolvePath(config.reportDirectory), logger)
  private def resolvePath(value: String): Path =
    val path = Paths.get(value.trim)
    if path.isAbsolute then path
    else Option(configPath.toAbsolutePath.getParent).map(_.resolve(path)).getOrElse(path)

object ConsoleApp:
  def create(configPath: Path, runner: CommandRunner, logger: Logger,
      input: BufferedReader, output: PrintStream): IO[Either[AppError, ConsoleApp]] =
    ConfigLoader.load(configPath).map { loaded =>
      loaded.flatMap { config => firstProfileIn(config) match
        case Some(profile) => Right(new ConsoleApp(config, profile, configPath, runner, logger, input, output))
        case None => Left(ConfigError.InvalidConfig(List(ConfigIssue.NoProfiles)))
      }
    }

  private[cli] def firstProfileIn(config: AppConfig): Option[Profile] =
    config.findProfile(config.defaultProfile).orElse(config.profiles.values.headOption)
