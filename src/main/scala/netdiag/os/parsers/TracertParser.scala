package netdiag.os.parsers

import netdiag.model.TraceHop

case class RouteTrace(
    hops: List[TraceHop],
    reachedTarget: Boolean,
    headerAddress: Option[String]
)

object TracertParser:

  private val hopLinePattern = "^\\s*(\\d+)\\s+(.+)$".r
  private val unitWords = List("мс", "ms")

  def parse(output: String): Option[RouteTrace] =
    val hopLines = TextTools.lines(output).filter(line => isHopLine(line))
    if hopLines.isEmpty then None
    else
      val hops = hopLines.map(toHop)
      val headerAddress = findHeaderAddress(TextTools.lines(output))
      Some(RouteTrace(hops, isReachedTarget(hops, headerAddress), headerAddress))

  private def isHopLine(line: String): Boolean =
    val matches = hopLinePattern.findFirstMatchIn(line)
    if !matches.isDefined then false
    else
      val rest = matches.get.group(2)
      rest.contains("*") ||
      extractTimes(rest.split("\\s+").toList).nonEmpty ||
      TextTools.ipv4Addresses(rest).nonEmpty

  private def toHop(line: String): TraceHop =
    val matchResult = hopLinePattern.findFirstMatchIn(line).get
    val index = matchResult.group(1).toInt
    val tokens = matchResult.group(2).trim.split("\\s+").toList
    val times = extractTimes(tokens)
    val addresses = tokens.map(token => cleanAddress(token)).filter(token => isAddressToken(token))
    TraceHop(index, addresses.headOption, times)

  //получаем задержки переходов
  private def extractTimes(tokens: List[String]): List[Long] =
    val result = List.newBuilder[Long]
    var index = 0
    while index < tokens.length do
      val token = tokens(index)
      if isTimeValue(token) then
        result += timeValue(token)
        if index + 1 < tokens.length && isUnit(tokens(index + 1)) then index += 2
        else index += 1
      else
        index += 1
    result.result()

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
    if digits.isEmpty then 0
    else if token.startsWith("<") then 0
    else digits.toLong

  //получаем ipv4 адрес
  private def findHeaderAddress(lines: List[String]): Option[String] =
    val result = List.newBuilder[String]
    for line <- lines do
      val openBracket = line.indexOf('[')
      val closeBracket = line.indexOf(']')
      if openBracket >= 0 && closeBracket > openBracket then
        result += line.substring(openBracket + 1, closeBracket).trim
    result.result().headOption

  private def isReachedTarget(hops: List[TraceHop], headerAddress: Option[String]): Boolean =
    val answered = List.newBuilder[Option[String]]
    for hop <- hops do
      if hop.answered then answered += hop.address
    val list = answered.result()
    if list.isEmpty then false
    else
      headerAddress match
        case Some(address) => list.last.contains(address)
        case None          => true
