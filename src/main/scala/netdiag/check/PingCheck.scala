package netdiag.check

import netdiag.effect.IO

import java.time.Instant
import netdiag.config.{Profile, Thresholds}
import netdiag.log.Logger
import netdiag.model.{CheckStatus, CheckType, PingResult}
import netdiag.os.OsDetector
import netdiag.os.parsers.{PingParser, PingStatistics}
import netdiag.process.{CommandResult, CommandRunner, ToolReport}

class PingCheck(runner: CommandRunner, logger: Logger):

  private val toolName = "ping"

  private val startReserveMilliseconds = 5000L

  def run(kind: CheckType, target: String, profile: Profile, tools: ToolReport): IO[PingResult] = IO.delay(perform(kind, target, profile, tools))

  private def perform(kind: CheckType, target: String, profile: Profile, tools: ToolReport): PingResult =
    val startedAt = Instant.now()
    if !tools.isAvailable(toolName) then return toolMissing(kind, target, startedAt)
    try
      logger.info(s"Начата проверка доступности: type=${kind.label}, target=$target")
      val arguments = OsDetector.pingArguments(target, profile.pingCount, profile.timeoutMilliseconds)
      val limit = profile.timeoutMilliseconds.toLong * profile.pingCount.toLong + startReserveMilliseconds
      val result = runner.run(toolName, arguments, limit)
      val finishedAt = Instant.now()
      logger.info(s"Проверка завершена: type=${kind.label}, код завершения=${result.exitCodeText}")

      if result.startError.isDefined then return processFailed(kind, target, startedAt, finishedAt, result)

      PingParser.parse(result.allOutput) match
        case Left(_) => formatNotRecognized(kind, target, startedAt, finishedAt, result)
        case Right(statistics) =>
          buildResult(kind, target, startedAt, finishedAt, result, statistics, profile.thresholds)
    catch
      case error: Exception => internalError(kind, target, startedAt, error)

  private def buildResult(
      kind: CheckType,
      target: String,
      startedAt: Instant,
      finishedAt: Instant,
      result: CommandResult,
      statistics: PingStatistics,
      thresholds: Thresholds
  ): PingResult =
    val warnings = List(
      Option.when(result.timedOut)(s"Превышено время ожидания: $target"),
      Option.when(statistics.sent == 0)(s"Узел $target не найден"),
      Option.when(!statistics.answered && kind == CheckType.ExternalPing)(
        "Внешний узел не отвечает на ping: некоторые узлы блокируют ICMP-запросы"
      ),
      Option.when(statistics.timeoutsInRow >= 2)(s"Обнаружены пропуски подряд: ${statistics.timeoutsInRow}"),
      Option.when(statistics.lossPercent >= thresholds.warningPacketLossPercent)(
        f"Потери пакетов: ${statistics.lossPercent}%.0f %% превышают порог профиля ${thresholds.warningPacketLossPercent}%.0f %%"
      ),
      statistics.avgMs
        .filter(value => value >= thresholds.warningLatencyMilliseconds)
        .map(value => s"Средняя задержка $value мс превышает порог профиля ${thresholds.warningLatencyMilliseconds} мс"),
      Option
        .when(!statistics.avgMs.exists(value => value >= thresholds.warningLatencyMilliseconds))(
          statistics.maxMs.filter(value => value >= thresholds.warningLatencyMilliseconds)
        )
        .flatten
        .map(value => s"Максимальная задержка $value мс превышает порог профиля ${thresholds.warningLatencyMilliseconds} мс")
    ).flatten

    val warningList = warnings
    val status = evaluateStatus(kind, statistics, thresholds, result.timedOut)
    logWarnings(kind, target, status, warningList)

    PingResult(
      kind = kind,
      target = target,
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = result.exitCode,
      status = status,
      sent = statistics.sent,
      received = statistics.received,
      lossPercent = statistics.lossPercent,
      minMs = statistics.minMs,
      avgMs = statistics.avgMs,
      maxMs = statistics.maxMs,
      timeoutsInRow = statistics.timeoutsInRow,
      jitterMs = jitter(statistics),
      warnings = warningList,
      complete = !result.timedOut,
      rawOutput = result.allOutput
    )

  private def jitter(statistics: PingStatistics): Option[Long] =
    (statistics.minMs, statistics.maxMs) match
      case (Some(minimum), Some(maximum)) => Some(maximum - minimum)
      case _                             => None

  //оценка состояния соединения
  private def evaluateStatus(
      kind: CheckType,
      statistics: PingStatistics,
      thresholds: Thresholds,
      timedOut: Boolean
  ): CheckStatus =
    if timedOut then CheckStatus.Failed
    else if statistics.sent == 0 then CheckStatus.Failed
    else if !statistics.answered && kind == CheckType.GatewayPing then CheckStatus.Failed
    else if !statistics.answered then CheckStatus.Warning
    else if statistics.lossPercent >= thresholds.criticalPacketLossPercent then CheckStatus.Failed
    else if statistics.lossPercent >= thresholds.warningPacketLossPercent then CheckStatus.Warning
    else if isSlow(statistics, thresholds) then CheckStatus.Warning
    else CheckStatus.Success

  private def isSlow(statistics: PingStatistics, thresholds: Thresholds): Boolean =
    val averageTooHigh = statistics.avgMs.exists(value => value >= thresholds.warningLatencyMilliseconds)
    val maximumTooHigh = statistics.maxMs.exists(value => value >= thresholds.warningLatencyMilliseconds)
    averageTooHigh || maximumTooHigh

  private def logWarnings(
      kind: CheckType,
      target: String,
      status: CheckStatus,
      warnings: List[String]
  ): Unit =
    if status == CheckStatus.Success then ()
    else logger.warn(s"Проверка доступности: type=${kind.label}, target=$target, результат=${status.label}")
    for line <- warnings do logger.warn(line)

  private def toolMissing(kind: CheckType, target: String, startedAt: Instant): PingResult =
    logger.warn(s"Проверка $target недоступна: утилита $toolName не найдена")
    emptyResult(kind, target, startedAt, Instant.now(), CheckStatus.Unavailable,
      List(s"Утилита $toolName не найдена"))

  private def processFailed(
      kind: CheckType,
      target: String,
      startedAt: Instant,
      finishedAt: Instant,
      result: CommandResult
  ): PingResult =
    val reason = result.startError.getOrElse("неизвестная ошибка")
    logger.error(s"Не удалось запустить $toolName для $target: $reason")
    emptyResult(kind, target, startedAt, finishedAt, CheckStatus.Unavailable,
      List(s"Не удалось запустить $toolName: $reason"), result.exitCode, result.allOutput)

  private def formatNotRecognized(
      kind: CheckType,
      target: String,
      startedAt: Instant,
      finishedAt: Instant,
      result: CommandResult
  ): PingResult =
    logger.warn(s"Формат вывода ping не распознан для $target, вывод сохранён в отчёте")
    emptyResult(kind, target, startedAt, finishedAt, CheckStatus.Failed,
      List("Формат вывода ping не распознан"), result.exitCode, result.allOutput, complete = false)

  private def internalError(kind: CheckType, target: String, startedAt: Instant, error: Exception): PingResult =
    logger.error(s"Проверка доступности $target завершилась внутренней ошибкой", error)
    emptyResult(kind, target, startedAt, Instant.now(), CheckStatus.Failed,
      List(s"Внутренняя ошибка проверки: ${error.getMessage}"), None, "", complete = false)

  private def emptyResult(
      kind: CheckType,
      target: String,
      startedAt: Instant,
      finishedAt: Instant,
      status: CheckStatus,
      warnings: List[String],
      exitCode: Option[Int] = None,
      rawOutput: String = "",
      complete: Boolean = false
  ): PingResult =
    PingResult(
      kind = kind,
      target = target,
      tool = toolName,
      startedAt = startedAt,
      finishedAt = finishedAt,
      exitCode = exitCode,
      status = status,
      sent = 0,
      received = 0,
      lossPercent = 0.0,
      minMs = None,
      avgMs = None,
      maxMs = None,
      timeoutsInRow = 0,
      jitterMs = None,
      warnings = warnings,
      complete = complete,
      rawOutput = rawOutput
    )
