package netdiag.os.parsers

case class LookupResult(
    resolved: Boolean,
    addresses: List[String],
    server: Option[String],
    timedOut: Boolean
)

object NsLookupParser:

  private val nameWords = List("имя", "name")
  private val timeoutWords = List("timed out", "timeout", "истекло время", "превышен интервал")
  private val notFoundWords = List("non-existent", "не существует", "can't find", "не удалось найти")

  def parse(output: String): LookupResult =
    val allLines = TextTools.lines(output)
    val allAddresses = TextTools.ipv4Addresses(output)
    val server = allAddresses.headOption
    val namePosition = findNameLine(allLines)
    val addresses =
      if namePosition < 0 then List.empty
      else
        val rest = allLines.drop(namePosition + 1).mkString(" ")
        TextTools.ipAddresses(rest)

    val timedOut = TextTools.containsAny(output, timeoutWords)
    val notFound = TextTools.containsAny(output, notFoundWords)
    val resolved = !addresses.isEmpty && !notFound && !timedOut

    LookupResult(
      resolved = resolved,
      addresses = addresses,
      server = server,
      timedOut = timedOut
    )

  private def findNameLine(lines: List[String]): Int =
    var position = -1
    var index = 0
    while position < 0 && index < lines.length do
      if isNameLine(lines(index)) then position = index
      index += 1
    position

  private def isNameLine(line: String): Boolean =
    val colonPosition = line.indexOf(":")
    if colonPosition <= 0 then false
    else nameWords.contains(line.take(colonPosition).trim.toLowerCase)
