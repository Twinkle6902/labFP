package netdiag.os.parsers

case class PingStatistics(
    sent: Int,
    received: Int,
    lossPercent: Double,
    minMs: Option[Long],
    avgMs: Option[Long],
    maxMs: Option[Long],
    timeoutsInRow: Int,
  recognized: Boolean
):
  def answered: Boolean = received > 0

object PingParser:

  private val timeoutWords = List(
    "превышен интервал ожидания", "истекло время ожидания",
    "request timed out", "timed out"
  )

  private val unreachableWords = List(
    "не удалось обнаружить узел", "не удалось найти узел",
    "could not find host", "transmit failed"
  )

  def parse(output: String): Option[PingStatistics] =
    val allLines = TextTools.lines(output)
    if allLines.isEmpty then return parseFailure
    if TextTools.containsAny(output, unreachableWords) then return Some(pingUnreachable)

    val candidates = candidateLines(allLines)
    val packetIndex = findPacketLineIndex(allLines, candidates)
    if packetIndex < 0 then parseFailure
    else
      val packetValues = candidates.find(entry => entry._1 == packetIndex).get._2
      val sent = packetValues(0).toInt
      val received = packetValues(1).toInt
      val loss = findLossPercent(allLines, packetIndex, sent, received)
      val times = firstValuesAfter(candidates, packetIndex)
      val statistics = PingStatistics(
        sent = sent,
        received = received,
        lossPercent = loss,
        minMs = times.map(values => values(0)),
        avgMs = times.map(values => values(2)),
        maxMs = times.map(values => values(1)),
        timeoutsInRow = countTimeoutsInRow(allLines),
        recognized = true
      )
      Some(statistics)

  //текст=число
  private def candidateLines(allLines: List[String]): List[(Int, List[Long])] =
    val result = List.newBuilder[(Int, List[Long])]
    var index = 0
    for line <- allLines do
      val values = TextTools.valuesAfterEquals(line)
      if values.length >= 3 then result += ((index, values))
      index += 1
    result.result()

  //строчки с процентами
  private def findPacketLineIndex(allLines: List[String], candidates: List[(Int, List[Long])]): Int =
    var result = -1
    for (index, values) <- candidates do
      if result < 0 && isPacketLine(allLines, index) then result = index
    if result < 0 && candidates.nonEmpty then result = candidates.head._1
    result

  private def isPacketLine(allLines: List[String], index: Int): Boolean =
    if TextTools.firstPercent(allLines(index)).isDefined then true
    else
      val nextIndex = index + 1
      nextIndex < allLines.length && TextTools.firstPercent(allLines(nextIndex)).isDefined

  //первая строка задержек после статистики пакетов
  private def firstValuesAfter(candidates: List[(Int, List[Long])], packetIndex: Int): Option[List[Long]] =
    var result: Option[List[Long]] = None
    for (index, values) <- candidates do
      if result.isEmpty && index > packetIndex then result = Some(values)
    result

  private def pingUnreachable: PingStatistics =
    PingStatistics(
      sent = 0,
      received = 0,
      lossPercent = 100.0,
      minMs = None,
      maxMs = None,
      avgMs = None,
      timeoutsInRow = 0,
      recognized = true
    )

  private def parseFailure: Option[PingStatistics] = None

  //берём проценты
  private def findLossPercent(allLines: List[String], packetIndex: Int, sent: Int, received: Int): Double =
    val candidates = List(allLines(packetIndex))
    if packetIndex + 1 < allLines.length then candidates :+ allLines(packetIndex + 1)
    var result: Option[Double] = None
    for line <- candidates do
      if result.isEmpty then result = TextTools.firstPercent(line)
    result match
      case Some(value) => value
      case None =>
        if sent > 0 then ((sent - received).toDouble / sent.toDouble) * 100.0
        else 100.0

  private def countTimeoutsInRow(allLines: List[String]): Int =
    var current = 0
    var best = 0
    for line <- allLines do
      if TextTools.containsAny(line, timeoutWords) then
        current += 1
        if current > best then best = current
      else
        current = 0
    best
