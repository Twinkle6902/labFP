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
    val server = TextTools.ipv4Addresses(output).headOption
    val addresses = findNameLine(allLines)
      .map(position => allLines.drop(position + 1).mkString(" "))
      .map(TextTools.ipAddresses)
      .getOrElse(List.empty)

    val timedOut = TextTools.containsAny(output, timeoutWords)
    val notFound = TextTools.containsAny(output, notFoundWords)
    val resolved = addresses.nonEmpty && !notFound && !timedOut

    LookupResult(
      resolved = resolved,
      addresses = addresses,
      server = server,
      timedOut = timedOut
    )

  private def findNameLine(lines: List[String]): Option[Int] =

    lines.zipWithIndex.collectFirst { case (line, index) if isNameLine(line) => index }

  private def isNameLine(line: String): Boolean =
    val colonPosition = line.indexOf(":")
    if colonPosition <= 0 then false
    else nameWords.contains(line.take(colonPosition).trim.toLowerCase)
