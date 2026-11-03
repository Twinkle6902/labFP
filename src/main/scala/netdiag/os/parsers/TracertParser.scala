package netdiag.os.parsers

import scala.annotation.tailrec
import netdiag.error.ParseError
import netdiag.model.TraceHop

case class RouteTrace(
    hops: List[TraceHop],
    reachedTarget: Boolean,
    headerAddress: Option[String]
)

object TracertParser:

  private val toolName = "tracert"

  private val hopLinePattern = "^\\s*(\\d+)\\s+(.+)$".r
  private val unitWords = List("мс", "ms")

  /** Разбирает вывод tracert; Left означает, что маршрут не распознан. */
  def parse(output: String): Either[ParseError, RouteTrace] =
    val lines = TextTools.lines(output)
    val hopLines = lines.filter(isHopLine)
    if lines.isEmpty then Left(ParseError.EmptyOutput(toolName))
    else if hopLines.isEmpty then Left(ParseError.UnrecognizedFormat(toolName))
    else
      val hops = hopLines.flatMap(toHop)
      val headerAddress = findHeaderAddress(lines)
      Right(RouteTrace(hops, isReachedTarget(hops, headerAddress), headerAddress))

  private def isHopLine(line: String): Boolean =
    hopLinePattern.findFirstMatchIn(line).exists { matchResult =>
      val rest = matchResult.group(2)
      rest.contains("*") ||
        extractTimes(rest.split("\\s+").toList).nonEmpty ||
        TextTools.ipv4Addresses(rest).nonEmpty
    }

  private def toHop(line: String): Option[TraceHop] =
    for
      matchResult <- hopLinePattern.findFirstMatchIn(line)
      index <- matchResult.group(1).toIntOption
    yield
      val tokens = matchResult.group(2).trim.split("\\s+").toList
      val times = extractTimes(tokens)
      val addresses = tokens.map(cleanAddress).filter(isAddressToken)
      TraceHop(index, addresses.headOption, times)

  //получаем задержки переходов
  @tailrec
  private def extractTimes(tokens: List[String], accumulated: List[Long] = List.empty): List[Long] =
    tokens match
      case Nil => accumulated.reverse
      case token :: rest =>
        if isTimeValue(token) then
          val remaining = if rest.headOption.exists(isUnit) then rest.tail else rest
          extractTimes(remaining, timeValue(token) :: accumulated)
        else extractTimes(rest, accumulated)

  private def isTimeValue(token: String): Boolean =
    val onlyDigits = token.forall(character => character.isDigit || character == '<' || character == '>')
    onlyDigits && token.exists(character => character.isDigit)

  private def isUnit(token: String): Boolean =
    unitWords.contains(token.toLowerCase)

  //проверка адрес ли это
  private def isAddressToken(token: String): Boolean =
    val clean = cleanAddress(token)
    if clean.isEmpty || clean.contains("*") then false
    else if TextTools.isIpv4(clean) then true
    else isIpv6Token(clean)

  private def cleanAddress(token: String): String =
    token.replace("[", "").replace("]", "").replace(",", "")

  private def isIpv6Token(token: String): Boolean =
    token.contains(":") &&
      token.forall(character => character.isDigit || character.isLetter || character == ':' || character == '.' || character == '%')

  private def timeValue(token: String): Long =
    val digits = token.filter(character => character.isDigit)
    if digits.isEmpty || token.startsWith("<") then 0L
    else digits.toLongOption.getOrElse(0L)

  //получаем ipv4 адрес
  private def findHeaderAddress(lines: List[String]): Option[String] =
    lines.flatMap(bracketedAddress).headOption

  private def bracketedAddress(line: String): Option[String] =
    val openBracket = line.indexOf('[')
    val closeBracket = line.indexOf(']')
    Option.when(openBracket >= 0 && closeBracket > openBracket)(
      line.substring(openBracket + 1, closeBracket).trim
    )

  private def isReachedTarget(hops: List[TraceHop], headerAddress: Option[String]): Boolean =
    val answeredAddresses = hops.collect { case hop if hop.answered => hop.address }
    answeredAddresses.lastOption match
      case None       => false
      case Some(last) => headerAddress.forall(address => last.contains(address))
