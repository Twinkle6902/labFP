package netdiag.check

import java.time.Instant
import netdiag.config.Profile
import netdiag.log.Logger
import netdiag.model.{CheckStatus, TraceHop, TraceResult}
import netdiag.os.OsDetector
import netdiag.os.parsers.TracertParser
import netdiag.process.{CommandResult, CommandRunner, ToolReport}

class TraceCheck(runner: CommandRunner, logger: Logger):

  private val toolName = "tracert"

  private val startReserveMilliseconds = 10000L

  private val slowHopMultiplier = 3L

  private val slowHopMinimumMs = 500L

  def run(target: String, profile: Profile, tools: ToolReport): TraceResult =
    val startedAt = Instant.now()
    if !tools.isAvailable(toolName) then return toolMissing(target, startedAt)
    try
      logger.info(s"Начата трассировка: target=$target")
      val arguments = OsDetector.traceArguments(target, profile.maximumRouteHops)
      val limit = profile.maximumRouteHops.toLong * 1000L + startReserveMilliseconds
      val result = runner.run(toolName, arguments, limit)
      val finishedAt = Instant.now()
      logger.info(s"Трассировка завершена: target=$target, код завершения=${result.exitCode}")

      if result.startError.isDefined then return processFailed(target, startedAt, finishedAt, result)

      TracertParser.parse(result.allOutput) match
        case None => formatNotRecognized(target, startedAt, finishedAt, result)
        case Some(trace) => buildResult(target, startedAt, finishedAt, result, trace.hops, trace.reachedTarget)
    catch
      case error: Exception => internalError(target, startedAt, error)

  private def buildResult(
      target: String,
      startedAt: Instant,
      finishedAt: Instant,
      result: CommandResult,
      hops: List[TraceHop],
      reachedTarget: Boolean
  ): TraceResult =
    val silent = hops.filter(hop => !hop.answered)
    val slow = slowHops(hops)

    val warnings = List.newBuilder[String]
    if result.timedOut then warnings += s"Превышено время ожидания трассировки: $target"
    if !reachedTarget then warnings += s"Конечная цель $target не достигнута"
    if silent.nonEmpty then
      warnings += s"Переходы без ответа: ${silent.map(hop => hop.index).mkString(", ")}"
    for hop <- slow do
      warnings += s"Резкий скачок задержки на переходе ${hop.index}"
    val warningList = warnings.result()

    val status = evaluateStatus(hops, reachedTarget, result.timedOut)
    if status != CheckStatus.Success then
      logger.warn(s"Трассировка: target=$target, результат=${status.label}")
    for line <- warningList do logger.warn(line)

    TraceResult(
      target = target,
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = result.exitCode,
      status = status,
      hops = hops,
      reachedTarget = reachedTarget,
      warnings = warningList,
      complete = !result.timedOut,
      rawOutput = result.allOutput
    )

  private def evaluateStatus(hops: List[TraceHop], reachedTarget: Boolean, timedOut: Boolean): CheckStatus =
    if hops.isEmpty then CheckStatus.Failed
    else if reachedTarget then CheckStatus.Success
    else if timedOut then CheckStatus.Warning
    else CheckStatus.Warning

  //средняя задержка
  private def hopAverage(hop: TraceHop): Option[Long] =
    if hop.timesMs.isEmpty then None
    else
      var sum = 0L
      for value <- hop.timesMs do sum += value
      Some(sum / hop.timesMs.length.toLong)

  private def overallAverage(hops: List[TraceHop]): Option[Long] =
    val values = hops.map(hop => hopAverage(hop)).filter(value => value.isDefined).map(value => value.get)
    if values.isEmpty then None
    else
      var sum = 0L
      for value <- values do sum += value
      Some(sum / values.length.toLong)

  private def slowHops(hops: List[TraceHop]): List[TraceHop] =
    overallAverage(hops) match
      case None => List.empty
      case Some(baseline) =>
        val result = List.newBuilder[TraceHop]
        for hop <- hops do
          hopAverage(hop) match
            case Some(value) =>
              if value >= slowHopMinimumMs && value >= baseline * slowHopMultiplier then result += hop
            case None => ()
        result.result()

  private def toolMissing(target: String, startedAt: Instant): TraceResult =
    logger.warn(s"Трассировка $target недоступна: утилита $toolName не найдена")
    emptyResult(target, startedAt, Instant.now(), CheckStatus.Unavailable,
      List(s"Утилита $toolName не найдена"))

  private def processFailed(target: String, startedAt: Instant, finishedAt: Instant, result: CommandResult): TraceResult =
    val reason = result.startError.getOrElse("неизвестная ошибка")
    logger.error(s"Не удалось запустить $toolName для $target: $reason")
    emptyResult(target, startedAt, finishedAt, CheckStatus.Unavailable,
      List(s"Не удалось запустить $toolName: $reason"), result.exitCode, result.allOutput)

  private def formatNotRecognized(target: String, startedAt: Instant, finishedAt: Instant, result: CommandResult): TraceResult =
    logger.warn(s"Формат вывода tracert не распознан для $target, вывод сохранён в отчёте")
    emptyResult(target, startedAt, finishedAt, CheckStatus.Failed,
      List("Формат вывода tracert не распознан"), result.exitCode, result.allOutput)

  private def internalError(target: String, startedAt: Instant, error: Exception): TraceResult =
    logger.error(s"Трассировка $target завершилась внутренней ошибкой", error)
    emptyResult(target, startedAt, Instant.now(), CheckStatus.Failed,
      List(s"Внутренняя ошибка проверки: ${error.getMessage}"), -1, "", complete = false)

  private def emptyResult(
      target: String,
      startedAt: Instant,
      finishedAt: Instant,
      status: CheckStatus,
      warnings: List[String],
      exitCode: Int = -1,
      rawOutput: String = "",
      complete: Boolean = false
  ): TraceResult =
    TraceResult(
      target = target,
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = exitCode,
      status = status,
      hops = List.empty,
      reachedTarget = false,
      warnings = warnings,
      complete = complete,
      rawOutput = rawOutput
    )
