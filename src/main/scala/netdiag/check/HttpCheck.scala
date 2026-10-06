package netdiag.check

import java.time.Instant
import netdiag.log.Logger
import netdiag.model.{CheckStatus, HttpResult}
import netdiag.os.OsDetector
import netdiag.os.parsers.{CurlParser, HttpInfo}
import netdiag.process.{CommandResult, CommandRunner, ToolReport}

class HttpCheck(runner: CommandRunner, logger: Logger):

  private val toolName = "curl"

  private val maxTimeSeconds = 20

  def run(url: String, slowThresholdMs: Int, tools: ToolReport): HttpResult =
    val startedAt = Instant.now()
    if !tools.isAvailable(toolName) then return toolMissing(url, startedAt)
    try
      logger.info(s"Начата проверка веб-ресурса: target=$url")
      val arguments = OsDetector.httpArguments(url, maxTimeSeconds)
      val result = runner.run(toolName, arguments, (maxTimeSeconds + 5) * 1000L)
      val finishedAt = Instant.now()
      logger.info(s"Проверка веб-ресурса завершена: target=$url, код завершения=${result.exitCode}")

      if result.startError.isDefined then return processFailed(url, startedAt, finishedAt, result)

      val info = CurlParser.parse(result.stdout, result.stderr, result.exitCode)
      val warnings = collectWarnings(url, info, result.timedOut, slowThresholdMs)
      val status = evaluateStatus(info, slowThresholdMs, result.timedOut)

      if status != CheckStatus.Success then
        logger.warn(s"Проверка веб-ресурса: target=$url, результат=${status.label}")
      for line <- warnings do logger.warn(line)

      HttpResult(
        target = url,
        tool = toolName,
        startedAt = startedAt,
        finishedAt = finishedAt,
        exitCode = result.exitCode,
        status = status,
        connected = info.connected,
        gotResponse = info.code.isDefined,
        code = info.code,
        finalUrl = info.finalUrl,
        redirects = info.redirects,
        elapsedMs = info.elapsedMs,
        tlsError = info.tlsError,
        timedOut = info.timedOut,
        errorMessage = info.errorMessage,
        warnings = warnings,
        complete = isComplete(info, result.timedOut),
        rawOutput = result.allOutput
      )
    catch
      case error: Exception => internalError(url, startedAt, error)

  private def collectWarnings(url: String, info: HttpInfo, timedOut: Boolean, slowThresholdMs: Int): List[String] =
    val warnings = List.newBuilder[String]
    if info.tlsError then warnings += s"Ошибка TLS при обращении к $url"
    if info.timedOut || timedOut then warnings += s"Превышено время ожидания: $url"
    if info.code.exists(code => code >= 400) then
      warnings += s"Сервер вернул код ответа: ${info.code.getOrElse(0)}"
    if !info.code.isDefined && info.errorMessage.isEmpty then
      warnings += s"Формат вывода curl не распознан для $url"
    if info.elapsedMs > slowThresholdMs then
      warnings += s"Медленный ответ: ${info.elapsedMs} мс"
    warnings.result()

  private def evaluateStatus(info: HttpInfo, slowThresholdMs: Int, timedOut: Boolean): CheckStatus =
    if info.tlsError then CheckStatus.Failed
    else if info.timedOut || timedOut then CheckStatus.Failed
    else if !info.code.isDefined then CheckStatus.Failed
    else if info.code.exists(code => code >= 400) then CheckStatus.Warning
    else if info.elapsedMs > slowThresholdMs then CheckStatus.Warning
    else CheckStatus.Success

  private def isComplete(info: HttpInfo, timedOut: Boolean): Boolean =
    !timedOut && (info.code.isDefined || info.errorMessage.isDefined)

  private def toolMissing(url: String, startedAt: Instant): HttpResult =
    logger.warn(s"Проверка $url недоступна: утилита $toolName не найдена")
    emptyResult(url, startedAt, Instant.now(), CheckStatus.Unavailable,
      List(s"Утилита $toolName не найдена"))

  private def processFailed(url: String, startedAt: Instant, finishedAt: Instant, result: CommandResult): HttpResult =
    val reason = result.startError.getOrElse("неизвестная ошибка")
    logger.error(s"Не удалось запустить $toolName для $url: $reason")
    emptyResult(url, startedAt, finishedAt, CheckStatus.Unavailable,
      List(s"Не удалось запустить $toolName: $reason"), result.exitCode, result.allOutput)

  private def internalError(url: String, startedAt: Instant, error: Exception): HttpResult =
    logger.error(s"Проверка веб-ресурса $url завершилась внутренней ошибкой", error)
    emptyResult(url, startedAt, Instant.now(), CheckStatus.Failed,
      List(s"Внутренняя ошибка проверки: ${error.getMessage}"), -1, "", complete = false)

  private def emptyResult(
      url: String,
      startedAt: Instant,
      finishedAt: Instant,
      status: CheckStatus,
      warnings: List[String],
      exitCode: Int = -1,
      rawOutput: String = "",
      complete: Boolean = false
  ): HttpResult =
    HttpResult(
      target = url,
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = exitCode,
      status = status,
      connected = false,
      gotResponse = false,
      code = None,
      finalUrl = None,
      redirects = 0,
      elapsedMs = 0L,
      tlsError = false,
      timedOut = false,
      errorMessage = None,
      warnings = warnings,
      complete = complete,
      rawOutput = rawOutput
    )
