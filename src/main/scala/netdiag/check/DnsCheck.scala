package netdiag.check

import netdiag.effect.IO

import java.time.Instant
import netdiag.log.Logger
import netdiag.model.{CheckStatus, DnsResult}
import netdiag.os.OsDetector
import netdiag.os.parsers.{LookupResult, NsLookupParser}
import netdiag.process.{CommandResult, CommandRunner, ToolReport}

class DnsCheck(runner: CommandRunner, logger: Logger):

  private val toolName = "nslookup"

  private val timeoutMilliseconds = 15000L

  def run(name: String, tools: ToolReport): IO[DnsResult] = IO.delay(perform(name, tools))

  private def perform(name: String, tools: ToolReport): DnsResult =
    val startedAt = Instant.now()
    if !tools.isAvailable(toolName) then return toolMissing(name, startedAt)
    try
      logger.info(s"Начата DNS-проверка: target=$name")
      val first = query(name)
      val second = if first.parsed.resolved then Some(query(name)) else None
      val finishedAt = Instant.now()

      val repeated = second.map(repeat => repeat.parsed.addresses.sorted == first.parsed.addresses.sorted)
      val addressList = first.parsed.addresses
      val rawOutput = joinOutput(first, second)

      if first.result.startError.isDefined then
        return processFailed(name, startedAt, finishedAt, first.result)

      val warnings = List(
        Option.when(first.parsed.timedOut)(s"Превышено время ожидания при разрешении $name"),
        Option.when(repeated.contains(false))(s"Повторный запрос вернул другие адреса: $name")
      ).flatten

      val warningList = warnings
      val status = evaluateStatus(first.parsed, repeated, first.result.timedOut)
      if status != CheckStatus.Success then
        logger.warn(s"DNS-проверка: target=$name, результат=${status.label}")
      for line <- warningList do logger.warn(line)
      logger.info(s"DNS-проверка завершена: target=$name, результат=${status.label}")

      DnsResult(
        target = name,
        tool = toolName,
        startedAt = startedAt,
        finishedAt = finishedAt,
        exitCode = first.result.exitCode,
        status = status,
        resolved = first.parsed.resolved,
        addresses = addressList,
        server = first.parsed.server,
        timedOut = first.parsed.timedOut,
        repeatedMatches = repeated,
        warnings = warningList,
        complete = !first.result.timedOut && addressList.nonEmpty,
        rawOutput = rawOutput
      )
    catch
      case error: Exception => internalError(name, startedAt, error)

  //запрос к днс серверу
  private def query(name: String): DnsQueryResult =
    val arguments = OsDetector.dnsArguments(name)
    val result = runner.run(toolName, arguments, timeoutMilliseconds)
    logger.info(s"DNS-запрос: target=$name, код завершения=${result.exitCodeText}")
    DnsQueryResult(result, NsLookupParser.parse(result.allOutput))

  private def joinOutput(first: DnsQueryResult, second: Option[DnsQueryResult]): String =
    second match
      case None => first.result.allOutput
      case Some(repeat) =>
        first.result.allOutput + System.lineSeparator() +
          "--- повторный запрос ---" + System.lineSeparator() +
          repeat.result.allOutput

  private def evaluateStatus(
      first: LookupResult,
      repeated: Option[Boolean],
      timedOut: Boolean
  ): CheckStatus =
    if timedOut then CheckStatus.Failed
    else if !first.resolved then CheckStatus.Failed
    else if repeated.contains(false) then CheckStatus.Warning
    else CheckStatus.Success

  private def toolMissing(name: String, startedAt: Instant): DnsResult =
    logger.warn(s"DNS-проверка $name недоступна: утилита $toolName не найдена")
    emptyResult(name, startedAt, Instant.now(), CheckStatus.Unavailable,
      List(s"Утилита $toolName не найдена"))

  private def processFailed(name: String, startedAt: Instant, finishedAt: Instant, result: CommandResult): DnsResult =
    val reason = result.startError.getOrElse("неизвестная ошибка")
    logger.error(s"Не удалось запустить $toolName для $name: $reason")
    emptyResult(name, startedAt, finishedAt, CheckStatus.Unavailable,
      List(s"Не удалось запустить $toolName: $reason"), result.exitCode, result.allOutput)

  private def internalError(name: String, startedAt: Instant, error: Exception): DnsResult =
    logger.error(s"DNS-проверка $name завершилась внутренней ошибкой", error)
    emptyResult(name, startedAt, Instant.now(), CheckStatus.Failed,
      List(s"Внутренняя ошибка проверки: ${error.getMessage}"), None, "", complete = false)

  private def emptyResult(
      name: String,
      startedAt: Instant,
      finishedAt: Instant,
      status: CheckStatus,
      warnings: List[String],
      exitCode: Option[Int] = None,
      rawOutput: String = "",
      complete: Boolean = false
  ): DnsResult =
    DnsResult(
      target = name,
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = exitCode,
      status = status,
      resolved = false,
      addresses = List.empty,
      server = None,
      timedOut = false,
      repeatedMatches = None,
      warnings = warnings,
      complete = complete,
      rawOutput = rawOutput
    )

private case class DnsQueryResult(result: CommandResult, parsed: LookupResult)
