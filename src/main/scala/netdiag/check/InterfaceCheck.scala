package netdiag.check

import netdiag.effect.IO

import java.time.Instant
import netdiag.config.Profile
import netdiag.log.Logger
import netdiag.model.{CheckStatus, InterfaceResult}
import netdiag.os.OsDetector
import netdiag.os.parsers.{IpConfigParser, ParsedInterfaces}
import netdiag.process.{CommandResult, CommandRunner, ToolReport}

class InterfaceCheck(runner: CommandRunner, logger: Logger):

  private val toolName = "ipconfig"

  private val timeoutMilliseconds = 20000L

  def run(profile: Profile, tools: ToolReport): IO[InterfaceResult] = IO.delay(perform(profile, tools))

  private def perform(profile: Profile, tools: ToolReport): InterfaceResult =
    val startedAt = Instant.now()
    if !tools.isAvailable(toolName) then return toolMissing(startedAt)
    try
      logger.info(s"Проверка интерфейсов: утилита=$toolName")
      val (program, arguments) = OsDetector.interfaceCommand
      val result = runner.run(program, arguments, timeoutMilliseconds)
      val finishedAt = Instant.now()
      logger.info(s"Проверка интерфейсов завершена: код завершения=${result.exitCodeText}")
      if result.startError.isDefined then return processFailed(startedAt, finishedAt, result)
      IpConfigParser.parse(result.allOutput) match
        case Left(_)      => formatNotRecognized(startedAt, finishedAt, result)
        case Right(parsed) => buildResult(profile, startedAt, finishedAt, result, parsed)
    catch
      case error: Exception =>
        internalError(startedAt, error)

  private def buildResult(
      profile: Profile,
      startedAt: Instant,
      finishedAt: Instant,
      result: CommandResult,
      parsed: ParsedInterfaces
  ): InterfaceResult =
    val routePresent = parsed.defaultRoutePresent || profile.gatewayAddress.isDefined
    val gateway = profile.gatewayAddress match
      case Some(address) => Some(address)
      case None          => parsed.gateway
    val activeWithAddress = parsed.interfaces.filter(info => info.active && info.ipv4Addresses.nonEmpty)

    val warnings = List(
      Option.when(activeWithAddress.isEmpty)("Активный интерфейс с IP-адресом не найден"),
      Option.when(!routePresent)("Маршрут по умолчанию не найден"),
      Option.when(gateway.isEmpty)("Адрес шлюза не определён")
    ).flatten
    val warningList = warnings

    val status = evaluateStatus(activeWithAddress, routePresent, gateway, result.timedOut)

    InterfaceResult(
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = result.exitCode,
      status = status,
      interfaces = parsed.interfaces,
      gateway = gateway,
      defaultRoutePresent = routePresent,
      warnings = warningList,
      complete = !result.timedOut,
      rawOutput = result.allOutput
    )

  private def evaluateStatus(
      activeWithAddress: List[netdiag.model.InterfaceInfo],
      routePresent: Boolean,
      gateway: Option[String],
      timedOut: Boolean
  ): CheckStatus =
    if timedOut then CheckStatus.Failed
    else if activeWithAddress.isEmpty then CheckStatus.Failed
    else if !routePresent then CheckStatus.Failed
    else if gateway.isEmpty then CheckStatus.Warning
    else CheckStatus.Success

  private def toolMissing(startedAt: Instant): InterfaceResult =
    logger.warn(s"Проверка интерфейсов недоступна: утилита $toolName не найдена")
    InterfaceResult(
      tool = toolName,
      startedAt = startedAt,
      finishedAt = Instant.now(),
      exitCode = None,
      status = CheckStatus.Unavailable,
      interfaces = List.empty,
      gateway = None,
      defaultRoutePresent = false,
      warnings = List(s"Утилита $toolName не найдена"),
      complete = false,
      rawOutput = ""
    )

  private def processFailed(startedAt: Instant, finishedAt: Instant, result: CommandResult): InterfaceResult =
    val reason = result.startError.getOrElse("неизвестная ошибка")
    logger.error(s"Не удалось запустить $toolName: $reason")
    InterfaceResult(
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = result.exitCode,
      status = CheckStatus.Unavailable,
      interfaces = List.empty,
      gateway = None,
      defaultRoutePresent = false,
      warnings = List(s"Не удалось запустить $toolName: $reason"),
      complete = false,
      rawOutput = result.allOutput
    )

  private def formatNotRecognized(startedAt: Instant, finishedAt: Instant, result: CommandResult): InterfaceResult =
    logger.warn("Формат вывода ipconfig не распознан, результат сохранён в отчёте")
    InterfaceResult(
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = result.exitCode,
      status = CheckStatus.Failed,
      interfaces = List.empty,
      gateway = None,
      defaultRoutePresent = false,
      warnings = List("Формат вывода ipconfig не распознан"),
      complete = false,
      rawOutput = result.allOutput
    )

  private def internalError(startedAt: Instant, error: Exception): InterfaceResult =
    logger.error("Проверка интерфейсов завершилась внутренней ошибкой", error)
    InterfaceResult(
      tool = toolName,
      startedAt = startedAt,
      finishedAt = Instant.now(),
      exitCode = None,
      status = CheckStatus.Failed,
      interfaces = List.empty,
      gateway = None,
      defaultRoutePresent = false,
      warnings = List(s"Внутренняя ошибка проверки интерфейсов: ${error.getMessage}"),
      complete = false,
      rawOutput = ""
    )
