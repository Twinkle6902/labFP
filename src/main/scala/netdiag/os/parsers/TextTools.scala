package netdiag.os.parsers

object TextTools:

  //не пустые строки
  def lines(text: String): List[String] =
    text.linesIterator.map(line => line.trim).filter(line => line.nonEmpty).toList

  def valuesAfterEquals(line: String): List[Long] =
    val pattern = "=\\s*(\\d+)".r
    val result = List.newBuilder[Long]
    for matchResult <- pattern.findAllMatchIn(line) do
      result += matchResult.group(1).toLong
    result.result()

  def numbers(line: String): List[Long] =
    val pattern = "\\d+".r
    val result = List.newBuilder[Long]
    for matchResult <- pattern.findAllMatchIn(line) do
      result += matchResult.group(0).toLong
    result.result()

  def firstNumberMatching(text: String, pattern: String): Option[Long] =
    val regex = pattern.r
    regex.findFirstMatchIn(text).map(matchResult => matchResult.group(1).toLong)

  def firstDecimal(text: String): Option[Double] =
    val pattern = "(\\d+[.,]\\d+)".r
    pattern.findFirstMatchIn(text).map(matchResult => matchResult.group(1).replace(",", ".").toDouble)

  def firstPercent(text: String): Option[Double] =
    val pattern = "(\\d+(?:[.,]\\d+)?)\\s*%".r
    pattern.findFirstMatchIn(text).map(matchResult => matchResult.group(1).replace(",", ".").toDouble)

  def ipv4Addresses(text: String): List[String] =
    val pattern = "\\b(?:\\d{1,3}\\.){3}\\d{1,3}\\b".r
    val found = pattern.findAllMatchIn(text).map(matchResult => matchResult.group(0)).toList
    found.filter(address => isIpv4(address)).distinct

  def ipv6Addresses(text: String): List[String] =
    val pattern = "(?<![0-9a-fA-F:])(?:[0-9a-fA-F]{0,4}:){2,7}[0-9a-fA-F]{0,4}(?![0-9a-fA-F:])".r
    pattern.findAllMatchIn(text).map(matchResult => matchResult.group(0)).toList.distinct

  def ipAddresses(text: String): List[String] =
    ipv4Addresses(text) ++ ipv6Addresses(text)

  def isIpv4(text: String): Boolean =
    val parts = text.split("\\.")
    if parts.length != 4 then false
    else
      var valid = true
      for part <- parts do
        if part.isEmpty then valid = false
        else if part.exists(character => character < '0' || character > '9') then valid = false
        else
          val number = part.toInt
          if number > 255 then valid = false
      valid

  def containsAny(text: String, words: List[String]): Boolean =
    val lower = text.toLowerCase
    var found = false
    for word <- words do
      if lower.contains(word) then found = true
    found
