package netdiag.os

object OsDetector:

  val CurlMarker = "__NETDIAG__"

  val requiredTools: List[String] = List("ipconfig", "ping", "nslookup", "tracert", "curl")

  def isWindows: Boolean =
    System.getProperty("os.name", "").toLowerCase.contains("win")

  def platformDescription: String =
    if isWindows then "windows" else System.getProperty("os.name", "неизвестно")

  def unsupportedSystemMessage: Option[String] =
    if isWindows then None
    else Some(s"Приложение поддерживает только Windows, а текущая система: ${System.getProperty("os.name")}")

  def interfaceCommand: (String, List[String]) = ("ipconfig", List("/all"))

  def pingArguments(target: String, count: Int, timeoutMs: Int): List[String] =
    List("-n", count.toString, "-w", timeoutMs.toString, target)

  def dnsArguments(name: String): List[String] = List(name)

  def traceArguments(target: String, maximumHops: Int): List[String] =
    List("-d", "-h", maximumHops.toString, "-w", "1000", target)

  //curl --silent --head --location --max-time 5 --write-out "__NETDIAG__ code=%{http_code} time=%{time_total} connect=%{time_connect} redirects=%{num_redirects} url=%{url_effective} ssl=%{ssl_verify_result} ip=%{remote_ip}" https://example.com
  def httpArguments(url: String, maxTimeSeconds: Int): List[String] =
    List("--silent", "--head", "--location", "--max-time", maxTimeSeconds.toString,
      "--write-out", curlWriteOut, url)

  def curlWriteOut: String =
    s"$CurlMarker code=%{http_code} time=%{time_total} connect=%{time_connect} " +
      s"redirects=%{num_redirects} url=%{url_effective} ssl=%{ssl_verify_result} ip=%{remote_ip}"
