package netdiag.cli

import java.io.BufferedReader
import java.io.PrintStream
import java.nio.file.{Path, Paths}
import java.time.Instant
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import netdiag.analysis.{ConclusionEngine, SessionComparer}
import netdiag.check.*
import netdiag.config.*
import netdiag.log.Logger
import netdiag.model.*
import netdiag.os.OsDetector
import netdiag.process.{CommandRunner, ToolReport}
import netdiag.report.{HistoryException, HistoryStore, ReportBuilder}

//читает команды и выполняет их 
class ConsoleApp(
    configPath: Path,
    runner: CommandRunner,
    logger: Logger,
    input: BufferedReader,
    output: PrintStream
):

  private val timeFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.systemDefault())

  private var config: AppConfig = ConfigLoader.load(configPath)
  private var history: HistoryStore = new HistoryStore(historyPath(), logger)
  private var profile: Profile = firstProfile()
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
        val command = CommandInterpreter.parse(line)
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
      case Command.Empty               => ()
      case Command.Error(message)      => say(s"Ошибка: $message")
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

    val startedAt = Instant.now()
    val checks = new CheckRunner(runner, logger).run(selected, tools, showCheckResult)
    val conclusion = ConclusionEngine.build(checks, selected.thresholds)
    val finishedAt = Instant.now()
    logger.info(s"Заключение: ${conclusion.title}")

    val warnings =
      if tools.missing.isEmpty then List.empty
      else List(s"часть проверок недоступна: не найдены утилиты ${tools.missingNames.mkString(", ")}")

    val session = DiagnosticSession(
      id = history.nextId(),
      startedAt = startedAt,
      finishedAt = finishedAt,
      profileName = selected.name,
      os = OsDetector.platformDescription,
      checks = checks.results,
      conclusion = conclusion,
      warnings = warnings
    )

    lastSession = Some(session)
    lastChecks = Some(checks)

    say("")
    sayConclusion(conclusion)
    sayAll(session.allWarnings.map(line => s"Предупреждение: $line"))

    try
      history.append(session)
      say("")
      say(s"Результат №${session.id} сохранён в историю.")
      val path = ReportBuilder.save(reportDirectory(), session, logger)
      say(s"Отчёт сохранён: $path")
    catch
      case error: HistoryException => say(s"Не удалось сохранить результат: ${error.getMessage}")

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
    val checks: Option[DiagnosticChecks] = lastChecks
    checks match
      case None => say("Диагностика ещё не выполнялась. Введите: diagnose")
      case Some(value) =>
        say(s"Результаты последнего запуска (профиль: ${profile.name}):")
        for result <- value.results do showCheckResult(result)
        val conclusion = ConclusionEngine.build(value, profile.thresholds)
        say("")
        sayConclusion(conclusion)

  private def showHistory(): Unit =
    tryHistory() match
      case Some(sessions) if sessions.nonEmpty =>
        say("Сохранённые запуски:")
        for session <- sessions.reverse do
          say(s"  №${session.id}  ${timeFormat.format(session.startedAt)}  " +
            s"профиль: ${session.profileName}  заключение: ${session.conclusion.title}")
      case Some(_) => say("История пуста.")
      case None    => ()

  private def tryHistory(): Option[List[DiagnosticSession]] =
    try Some(history.load())
    catch
      case error: HistoryException =>
        say(s"Не удалось прочитать историю: ${error.getMessage}")
        None

  private def compareSessions(firstId: Int, secondId: Int): Unit =
    tryHistory() match
      case None => ()
      case Some(sessions) =>
        val first = sessions.find(session => session.id == firstId)
        val second = sessions.find(session => session.id == secondId)
        (first, second) match
          case (Some(left), Some(right)) =>
            sayAll(SessionComparer.compare(left, right).describe)
          case _ =>
            val known = sessions.map(session => s"№${session.id}").mkString(", ")
            say(s"В истории нет указанных запусков. Доступны: $known")

  private def makeReport(): Unit =
    val session = lastSession match
      case Some(value) => Some(value)
      case None        => tryHistory().flatMap(_.lastOption)
    session match
      case None => say("Нет данных для отчёта. Сначала выполните диагностику: diagnose")
      case Some(value) => saveReport(value)

  private def saveReport(session: DiagnosticSession): Unit =
    try
      val path = ReportBuilder.save(reportDirectory(), session, logger)
      say(s"Отчёт сохранён: $path")
    catch
      case error: HistoryException => say(s"Не удалось сохранить отчёт: ${error.getMessage}")

  private def reloadConfig(): Unit =
    try
      val updated = ConfigLoader.reload(configPath)
      val validation = ConfigValidator.validate(updated)
      if !validation.isValid then
        say("Конфигурация прочитана, но содержит ошибки:")
        sayAll(validation.errors)
        say("Прежняя конфигурация осталась в силе.")
      else
        config = updated
        history = new HistoryStore(historyPath(), logger)
        profile = updated.findProfile(profile.name).getOrElse(firstProfile())
        say("Конфигурация перечитана из файла.")
        sayAll(validation.warnings)
    catch
      case error: ConfigException => say(s"Не удалось перечитать конфигурацию: ${error.getMessage}")

  private def createProfile(): Unit =
    def ask(question: String): String =
      output.print(question)
      output.flush()
      val answer = input.readLine()
      if answer == null then "" else answer

    ProfileFactory.create(ask, line => say(line)) match
      case Left(errors) =>
        say("Профиль не создан:")
        sayAll(errors)
      case Right(created) =>
        try
          val latest =
            try ConfigLoader.reload(configPath)
            catch case _: ConfigException => config
          val updated = latest.withProfile(created)
          ConfigLoader.save(configPath, updated)
          config = updated
          say(s"Профиль '${created.name}' сохранён в конфигурационном файле.")
        catch
          case error: ConfigException => say(s"Не удалось сохранить профиль: ${error.getMessage}")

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
      profile.gatewayAddress match
        case Some(address) => Some(address)
        case None =>
          val known = lastChecks.flatMap(_.interfaceResult).flatMap(_.gateway)
          if known.isDefined then known
          else
            val fresh = new InterfaceCheck(runner, logger).run(profile, tools)
            lastChecks = Some(addResult(fresh))
            fresh.gateway

  private def remember(result: CheckResult): Unit =
    lastChecks = Some(addResult(result))

  private def addResult(result: CheckResult): DiagnosticChecks =
    val existing = lastChecks.map(_.results).getOrElse(List.empty)
    val updated = existing.filterNot(check => check.checkType == result.checkType) :+ result
    DiagnosticChecks(tools, updated)

  private def historyPath(): Path = resolvePath(config.historyFile)

  private def reportDirectory(): Path = resolvePath(config.reportDirectory)

  private def resolvePath(value: String): Path =
    val path = Paths.get(value.trim)
    if path.isAbsolute then path
    else
      val parent = configPath.toAbsolutePath.getParent
      if parent == null then path else parent.resolve(path)

  private def firstProfile(): Profile =
    config.findProfile(config.defaultProfile) match
      case Some(found) => found
      case None =>
        config.profiles.values.toList.headOption match
          case Some(found) => found
          case None         => throw ConfigException("в конфигурации не задано ни одного профиля")
