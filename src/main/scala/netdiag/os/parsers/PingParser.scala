package netdiag.os.parsers

import netdiag.error.ParseError

case class PingStatistics(
    sent: Int,
    received: Int,
    lossPercent: Double,
    minMs: Option[Long],
    avgMs: Option[Long],
    maxMs: Option[Long],
    timeoutsInRow: Int
):
  def answered: Boolean = received > 0

object PingParser:

  private val toolName = "ping"

  private val timeoutWords = List(
    "превышен интервал ожидания", "истекло время ожидания",
    "request timed out", "timed out"
  )

  private val unreachableWords = List(
    "не удалось обнаружить узел", "не удалось найти узел",
    "could not find host", "transmit failed"
  )

  private val unreachableStatistics = PingStatistics(
    sent = 0,
    received = 0,
    lossPercent = 100.0,
    minMs = None,
    avgMs = None,
    maxMs = None,
    timeoutsInRow = 0
  )

  /** Разбирает вывод ping; Left означает, что вывод пуст или не распознан. */
  def parse(output: String): Either[ParseError, PingStatistics] =
    val allLines = TextTools.lines(output)
    if allLines.isEmpty then Left(ParseError.EmptyOutput(toolName))
    else if TextTools.containsAny(output, unreachableWords) then Right(unreachableStatistics)
    else statisticsOf(allLines).toRight(ParseError.UnrecognizedFormat(toolName))

  private def statisticsOf(allLines: List[String]): Option[PingStatistics] =
    val candidates = candidateLines(allLines)
    for
      packetIndex <- findPacketLineIndex(allLines, candidates)
      packetValues <- candidates.collectFirst {
        case (index, values) if index == packetIndex => values
      }
      sentValue <- packetValues.headOption
      receivedValue <- packetValues.lift(1)
    yield
      val sent = sentValue.toInt
      val received = receivedValue.toInt
      val times = firstValuesAfter(candidates, packetIndex)
      PingStatistics(
        sent = sent,
        received = received,
        lossPercent = findLossPercent(allLines, packetIndex, sent, received),
        minMs = times.flatMap(_.lift(0)),
        avgMs = times.flatMap(_.lift(2)),
        maxMs = times.flatMap(_.lift(1)),
        timeoutsInRow = countTimeoutsInRow(allLines)
      )

  //текст=число
  private def candidateLines(allLines: List[String]): List[(Int, List[Long])] =
    allLines.zipWithIndex
      .map { case (line, index) => (index, TextTools.valuesAfterEquals(line)) }
      .filter { case (_, values) => values.lengthCompare(3) >= 0 }

  //строчки с процентами
  private def findPacketLineIndex(allLines: List[String], candidates: List[(Int, List[Long])]): Option[Int] =
    candidates
      .collectFirst { case (index, _) if isPacketLine(allLines, index) => index }
      .orElse(candidates.headOption.map { case (index, _) => index })

  private def isPacketLine(allLines: List[String], index: Int): Boolean =
    allLines.lift(index).flatMap(TextTools.firstPercent).isDefined ||
      allLines.lift(index + 1).flatMap(TextTools.firstPercent).isDefined

  //первая строка задержек после статистики пакетов
  private def firstValuesAfter(candidates: List[(Int, List[Long])], packetIndex: Int): Option[List[Long]] =
    candidates.collectFirst { case (index, values) if index > packetIndex => values }

  //берём проценты
  private def findLossPercent(allLines: List[String], packetIndex: Int, sent: Int, received: Int): Double =
    List(packetIndex, packetIndex + 1)
      .flatMap(allLines.lift)
      .flatMap(TextTools.firstPercent)
      .headOption
      .getOrElse(calculatedLoss(sent, received))

  private def calculatedLoss(sent: Int, received: Int): Double =
    if sent > 0 then ((sent - received).toDouble / sent.toDouble) * 100.0
    else 100.0

  private def countTimeoutsInRow(allLines: List[String]): Int =
    allLines
      .foldLeft((0, 0)) { case ((current, best), line) =>
        if TextTools.containsAny(line, timeoutWords) then
          val next = current + 1
          (next, math.max(best, next))
        else (0, best)
      }
      ._2
