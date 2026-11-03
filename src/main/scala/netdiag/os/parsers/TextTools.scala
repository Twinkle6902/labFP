package netdiag.os.parsers

object TextTools:

  //не пустые строки
  def lines(text: String): List[String] =
    text.linesIterator.map(line => line.trim).filter(line => line.nonEmpty).toList

  def valuesAfterEquals(line: String): List[Long] =
    val pattern = "=\\s*(\\d+)".r
    pattern.findAllMatchIn(line).flatMap(matchResult => matchResult.group(1).toLongOption).toList

  def numbers(line: String): List[Long] =
    val pattern = "\\d+".r
    pattern.findAllMatchIn(line).flatMap(matchResult => matchResult.group(0).toLongOption).toList

  def firstNumberMatching(text: String, pattern: String): Option[Long] =
    val regex = pattern.r
    regex.findFirstMatchIn(text).flatMap(matchResult => matchResult.group(1).toLongOption)

  def firstDecimal(text: String): Option[Double] =
    val pattern = "(\\d+[.,]\\d+)".r
    pattern.findFirstMatchIn(text)
      .flatMap(matchResult => matchResult.group(1).replace(",", ".").toDoubleOption)

  def firstPercent(text: String): Option[Double] =
    val pattern = "(\\d+(?:[.,]\\d+)?)\\s*%".r
    pattern.findFirstMatchIn(text)
      .flatMap(matchResult => matchResult.group(1).replace(",", ".").toDoubleOption)

  def ipv4Addresses(text: String): List[String] =
    val pattern = "\\b(?:\\d{1,3}\\.){3}\\d{1,3}\\b".r
    pattern.findAllMatchIn(text)
      .map(matchResult => matchResult.group(0))
      .filter(isIpv4)
      .toList
      .distinct

  def ipv6Addresses(text: String): List[String] =
    val pattern = "(?<![0-9a-fA-F:])(?:[0-9a-fA-F]{0,4}:){2,7}[0-9a-fA-F]{0,4}(?![0-9a-fA-F:])".r
    pattern.findAllMatchIn(text).map(matchResult => matchResult.group(0)).toList.distinct

  def ipAddresses(text: String): List[String] =
    ipv4Addresses(text) ++ ipv6Addresses(text)

  def isIpv4(text: String): Boolean =
    val parts = text.split("\\.")
    parts.length == 4 && parts.forall(isIpv4Part)

  private def isIpv4Part(part: String): Boolean =
    part.nonEmpty &&
      part.forall(character => character >= '0' && character <= '9') &&
      part.toIntOption.exists(number => number <= 255)

  def containsAny(text: String, words: List[String]): Boolean =
    val lower = text.toLowerCase
    words.exists(word => lower.contains(word))
