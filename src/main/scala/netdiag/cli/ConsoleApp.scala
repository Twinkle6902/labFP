package netdiag.cli

import java.io.BufferedReader
import java.io.PrintStream
import java.nio.file.{Path, Paths}
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import netdiag.analysis.{ConclusionEngine, SessionComparer}
import netdiag.app.{Diagnosis, DiagnosticService}
import netdiag.check.*
import netdiag.config.*
import netdiag.error.{AppError, ConfigError, ConfigIssue, HistoryError}
import netdiag.log.Logger
import netdiag.model.*
import netdiag.process.{CommandRunner, ToolReport}
import netdiag.report.HistoryStore

//читает команды и выполняет их 
class ConsoleApp private (
    initialConfig: AppConfig,
    initialProfile: Profile,
    configPath: Path,
    runner: CommandRunner,
    logger: Logger,
    input: BufferedReader,
    output: PrintStream
):

  private val timeFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.systemDefault())

  private var config: AppConfig = initialConfig
  private var history: HistoryStore = new HistoryStore(historyPath(), logger)
  private var profile: Profile = initialProfile
  private var lastSession: Option[DiagnosticSession] = None
  private var lastChecks: Option[DiagnosticChecks] = None
  private var tools: ToolReport = ToolAvailabilityCheck.run(logger)

  def run(): Unit =
    greet()
    var running = true
    while running do
      output.print("> ")
      output.flush()
      val line = input.readLine()
      if line == null then running = false
      else
        CommandInterpreter.parse(line) match
          case Left(error) =>
            logger.info("Команда пользователя: ошибка разбора")
            for message <- error.describe do say(s"Ошибка: $message")
          case Right(None) => ()
          case Right(Some(command)) =>
            logger.info(s"Команда пользователя: ${command.label}")
            command match
              case Command.Exit => running = false
              case other        => execute(other)
    logger.info("Работа приложения завершена")

  def execute(command: Command): Unit =
    command match
      case Command.Profiles            => showProfiles()
      case Command.Diagnose(name)      => diagnose(name)
      case Command.SelectProfile(name) => selectProfile(name)
      case Command.Ping(target)        => runPing(target)
      case Command.Dns(name)           => runDns(name)
      case Command.Http(url)           => runHttp(url)
      case Command.Trace(target)       => runTrace(target)
      case Command.Results             => showResults()
      case Command.History             => showHistory()
      case Command.Compare(first, second) => compareSessions(first, second)
      case Command.Report              => makeReport()
      case Command.Reload              => reloadConfig()
      case Command.NewProfile          => createProfile()
      case Command.Help                => showHelp()
      case Command.Exit                => ()


  private def showProfiles(): Unit =
    say("Профили:")
    for name <- config.profileNames do
      val marker = if name == profile.name then " (текущий)" else ""
      sayAll(config.profiles(name).describe)
      say(s"$marker")
      say("")

  private def diagnose(profileName: Option[String]): Unit =
    profileName match
      case Some(name) =>
        if !config.hasProfile(name) then
          say(s"Профиль '$name' не найден. Доступные профили: ${config.profileNames.mkString(", ")}")
        else diagnose(config.profiles(name))
      case None => diagnose(profile)

  private def diagnose(selected: Profile): Unit =
    profile = selected
    say(s"Полная диагностика по профилю: ${selected.name}")
    sayAll(selected.describe)
    say("")
    say("Проверка системных утилит:")
    tools = ToolAvailabilityCheck.run(logger)
    sayAll(tools.describe)
    sayAll(tools.unavailableMessage)

    val service = diagnosticService()
    service.run(selected, tools, showCheckResult) match
      case Left(error) =>
        for line <- error.describe do say(s"Не удалось определить номер запуска: $line")
      case Right(diagnosis) =>
        lastSession = Some(diagnosis.session)
        lastChecks = Some(diagnosis.checks)

        say("")
        sayConclusion(diagnosis.conclusion)
        sayAll(diagnosis.session.allWarnings.map(line => s"Предупреждение: $line"))

        saveDiagnosis(service, diagnosis)

  private def saveDiagnosis(service: DiagnosticService, diagnosis: Diagnosis): Unit =
    service.remember(diagnosis.session) match
      case Left(error) =>
        for line <- error.describe do say(s"Не удалось сохранить результат: $line")
      case Right(_) =>
        say("")
        say(s"Результат №${diagnosis.session.id} сохранён в историю.")
        service.writeReport(diagnosis.session) match
          case Right(path) => say(s"Отчёт сохранён: $path")
          case Left(error) =>
            for line <- error.describe do say(s"Не удалось сохранить отчёт: $line")

  private def selectProfile(name: String): Unit =
    if !config.hasProfile(name) then
      say(s"Профиль '$name' не найден. Доступные профили: ${config.profileNames.mkString(", ")}")
    else
      profile = config.profiles(name)
      say(s"Текущий профиль: ${profile.name}")

  private def runPing(target: String): Unit =
    resolveTarget(target) match
      case None =>
        say("Не удалось определить адрес шлюза.")
        say("Укажите адрес явно или выполните полную диагностику: diagnose")
      case Some(address) =>
        val kind = if isGatewayKeyword(target) then CheckType.GatewayPing else CheckType.ExternalPing
        val result = new PingCheck(runner, logger).run(kind, address, profile, tools)
        showCheckResult(result)
        remember(result)

  private def runDns(name: String): Unit =
    val result = new DnsCheck(runner, logger).run(name, tools)
    showCheckResult(result)
    remember(result)

  private def runHttp(url: String): Unit =
    if !Format.isHttpUrl(url) then
      say(s"Адрес '$url' должен начинаться с http:// или https://")
    else
      val result = new HttpCheck(runner, logger).run(url, profile.thresholds.warningHttpTimeMilliseconds, tools)
      showCheckResult(result)
      remember(result)

  private def runTrace(target: String): Unit =
    val result = new TraceCheck(runner, logger).run(target, profile, tools)
    showCheckResult(result)
    remember(result)

  private def showResults(): Unit =
    lastChecks match
      case None => say("Диагностика ещё не выполнялась. Введите: diagnose")
      case Some(value) =>
        say(s"Результаты последнего запуска (профиль: ${profile.name}):")
        for result <- value.results do showCheckResult(result)
        val conclusion = ConclusionEngine.build(value, profile.thresholds)
        say("")
        sayConclusion(conclusion)

  private def showHistory(): Unit =
    loadHistory() match
      case Right(sessions) if sessions.nonEmpty =>
        say("Сохранённые запуски:")
        for session <- sessions.reverse do
          say(s"  №${session.id}  ${timeFormat.format(session.startedAt)}  " +
            s"профиль: ${session.profileName}  заключение: ${session.conclusion.title}")
      case Right(_) => say("История пуста.")
      case Left(error) =>
        for line <- error.describe do say(s"Не удалось прочитать историю: $line")

  private def loadHistory(): Either[HistoryError, List[DiagnosticSession]] =
    history.load()

  private def compareSessions(firstId: Int, secondId: Int): Unit =
    loadHistory() match
      case Left(error) =>
        for line <- error.describe do say(s"Не удалось прочитать историю: $line")
      case Right(sessions) =>
        val first = sessions.find(session => session.id == firstId)
        val second = sessions.find(session => session.id == secondId)
        (first, second) match
          case (Some(left), Some(right)) =>
            sayAll(SessionComparer.compare(left, right).describe)
          case _ =>
            val available = sessions.map(_.id)
            List(firstId, secondId).filterNot(available.contains) match
              case missingId :: _ =>
                for line <- HistoryError.SessionMissing(missingId, available).describe do say(line)
              case Nil =>
                say("В истории нет указанных запусков")

  private def makeReport(): Unit =
    lastSession match
      case Some(session) => saveReport(session)
      case None =>
        loadHistory() match
          case Left(error) =>
            for line <- error.describe do say(s"Не удалось прочитать историю: $line")
            say("Нет данных для отчёта. Сначала выполните диагностику: diagnose")
          case Right(sessions) =>
            sessions.lastOption match
              case Some(session) => saveReport(session)
              case None => say("Нет данных для отчёта. Сначала выполните диагностику: diagnose")

  private def saveReport(session: DiagnosticSession): Unit =
    diagnosticService().writeReport(session) match
      case Right(path)  => say(s"Отчёт сохранён: $path")
      case Left(error)  => for line <- error.describe do say(s"Не удалось сохранить отчёт: $line")

  private def reloadConfig(): Unit =
    ConfigLoader.reload(configPath) match
      case Left(error) =>
        say(s"Не удалось перечитать конфигурацию: ${error.describe.mkString(" ")}")
      case Right(updated) =>
        val validation = ConfigValidator.validate(updated)
        if !validation.isValid then
          say("Конфигурация прочитана, но содержит ошибки:")
          sayAll(validation.errors.map(issue => issue.describe))
          say("Прежняя конфигурация осталась в силе.")
        else
          config = updated
          history = new HistoryStore(historyPath(), logger)
          profile = updated.findProfile(profile.name)
            .orElse(ConsoleApp.firstProfileIn(updated))
            .getOrElse(profile)
          say("Конфигурация перечитана из файла.")
          sayAll(validation.warnings.map(issue => issue.describe))

  private def createProfile(): Unit =
    def ask(question: String): String =
      output.print(question)
      output.flush()
      val answer = input.readLine()
      if answer == null then "" else answer

    ProfileFactory.create(ask, line => say(line)) match
      case Left(error) =>
        say("Профиль не создан:")
        sayAll(error.describe)
      case Right(created) =>
        val latest = ConfigLoader.reload(configPath).getOrElse(config)
        val updated = latest.withProfile(created)
        ConfigLoader.save(configPath, updated) match
          case Left(error) =>
            say(s"Не удалось сохранить профиль: ${error.describe.mkString(" ")}")
          case Right(_) =>
            config = updated
            say(s"Профиль '${created.name}' сохранён в конфигурационном файле.")

  private def showHelp(): Unit =
    sayAll(CommandInterpreter.helpLines)

  //вывод результатов

  private def showCheckResult(result: CheckResult): Unit =
    say("")
    say(s"[${result.status.label}] ${result.checkType.label}: ${result.target}")
    sayAll(result.describe)
    for line <- result.warnings do say(s"  ! $line")

  private def sayConclusion(conclusion: Conclusion): Unit =
    sayAll(conclusion.describe)

  private def greet(): Unit =
    say("Диагностика сетевого подключения.")
    say(s"Текущий профиль: ${profile.name}")
    say("Введите help для списка команд.")
    say("")

  private def say(text: String): Unit =
    output.println(text)
    output.flush()

  private def sayAll(lines: List[String]): Unit =
    for line <- lines do say(line)


  private def isGatewayKeyword(target: String): Boolean =
    val text = target.trim.toLowerCase
    text == "gateway" || text == "шлюз" || text == "gw"

  private def resolveTarget(target: String): Option[String] =
    if !isGatewayKeyword(target) then Some(target.trim)
    else
      profile.gatewayAddress
        .orElse(lastChecks.flatMap(_.interfaceResult).flatMap(_.gateway))
        .orElse {
          val fresh = new InterfaceCheck(runner, logger).run(profile, tools)
          lastChecks = Some(addResult(fresh))
          fresh.gateway
        }

  private def remember(result: CheckResult): Unit =
    lastChecks = Some(addResult(result))

  private def addResult(result: CheckResult): DiagnosticChecks =
    diagnosticService().withResult(lastChecks, tools, result)

  private def diagnosticService(): DiagnosticService =
    new DiagnosticService(runner, history, reportDirectory(), logger)

  private def historyPath(): Path = resolvePath(config.historyFile)

  private def reportDirectory(): Path = resolvePath(config.reportDirectory)

  private def resolvePath(value: String): Path =
    val path = Paths.get(value.trim)
    if path.isAbsolute then path
    else
      val parent = configPath.toAbsolutePath.getParent
      if parent == null then path else parent.resolve(path)

object ConsoleApp:

  /** Создаёт приложение: загружает конфигурацию и выбирает начальный профиль. */
  def create(
      configPath: Path,
      runner: CommandRunner,
      logger: Logger,
      input: BufferedReader,
      output: PrintStream
  ): Either[AppError, ConsoleApp] =
    ConfigLoader.load(configPath).flatMap { loaded =>
      firstProfileIn(loaded) match
        case Some(profile) => Right(new ConsoleApp(loaded, profile, configPath, runner, logger, input, output))
        case None          => Left(ConfigError.InvalidConfig(List(ConfigIssue.NoProfiles)))
    }

  /** Первый доступный профиль: по умолчанию или любой из конфигурации. */
  private[cli] def firstProfileIn(config: AppConfig): Option[Profile] =
    config.findProfile(config.defaultProfile) match
      case Some(found) => Some(found)
      case None        => config.profiles.values.toList.headOption
