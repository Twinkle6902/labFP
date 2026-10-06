package netdiag.os.parsers

import netdiag.os.OsDetector

case class HttpInfo(
    code: Option[Int],
    finalUrl: Option[String],
    redirects: Int,
    elapsedMs: Long,
    connectMs: Option[Long],
    connected: Boolean,
    tlsError: Boolean,
    timedOut: Boolean,
    errorMessage: Option[String]
)

object CurlParser:

  private val tlsErrorWords = List(
    "ssl certificate problem", "schannel", "openssl ssl", "certificate verify failed",
    "tls", "ssl"
  )

  private val timeoutWords = List("timed out", "timeout", "operation timed out", "превышено время")
  private val connectionWords = List(
    "couldn't connect", "could not connect", "failed to connect", "connection refused",
    "не удалось подключиться", "отказано в соединении"
  )
  private val dnsWords = List("could not resolve host", "name or service not known", "не удалось разрешить")

  def parse(stdout: String, stderr: String, exitCode: Int): HttpInfo =
    val markerLine = findMarkerLine(stdout)
    val allErrors = stdout + "\n" + stderr
    val code = readInt(markerLine, "code")
    val timeSeconds = readDouble(markerLine, "time")
    val connectSeconds = readDouble(markerLine, "connect")
    val redirects = readInt(markerLine, "redirects").getOrElse(0)
    val url = readString(markerLine, "url").filter(value => value.nonEmpty)
    val sslVerify = readInt(markerLine, "ssl")

    val timedOut = TextTools.containsAny(allErrors, timeoutWords) || exitCode == 28
    val connectionFailed =
      TextTools.containsAny(allErrors, connectionWords) || exitCode == 7
    val dnsFailed = TextTools.containsAny(allErrors, dnsWords) || exitCode == 6
    val tlsProblem =
      sslVerify.exists(value => value != 0) || TextTools.containsAny(stderr.toLowerCase, tlsErrorWords)

    val elapsed = timeSeconds match
      case Some(seconds) => (seconds * 1000.0).toLong
      case None          => 0L

    val connected =
      if code.isDefined then true
      else connectSeconds.exists(value => value > 0.0)

    HttpInfo(
      code = code,
      finalUrl = url,
      redirects = redirects,
      elapsedMs = elapsed,
      connectMs = connectSeconds.map(seconds => (seconds * 1000.0).toLong),
      connected = connected,
      tlsError = tlsProblem,
      timedOut = timedOut,
      errorMessage = findErrorMessage(stderr, exitCode, timedOut, connectionFailed, dnsFailed)
    )

  private def findMarkerLine(stdout: String): Option[String] =
    val result = List.newBuilder[String]
    for line <- TextTools.lines(stdout) do
      if line.contains(OsDetector.CurlMarker) then result += line
    result.result().headOption

  private def fieldValue(line: String, name: String): Option[String] =
    val markerPosition = line.indexOf(OsDetector.CurlMarker)
    if markerPosition < 0 then None
    else
      val rest = line.drop(markerPosition + OsDetector.CurlMarker.length)
      val parts = rest.trim.split("\\s+").toList
      val withPrefix = parts.filter(part => part.startsWith(name + "="))
      if withPrefix.isEmpty then None
      else Some(withPrefix.head.drop(name.length + 1))

  private def readString(line: Option[String], name: String): Option[String] =
    line match
      case Some(text) => fieldValue(text, name)
      case None       => None

  private def readInt(line: Option[String], name: String): Option[Int] =
    readString(line, name).map(value => value.trim.toIntOption.getOrElse(0))

  private def readDouble(line: Option[String], name: String): Option[Double] =
    readString(line, name).map(value => value.trim.toDoubleOption.getOrElse(0.0))

  private def findErrorMessage(
      stderr: String,
      exitCode: Int,
      timedOut: Boolean,
      connectionFailed: Boolean,
      dnsFailed: Boolean
  ): Option[String] =
    if timedOut then Some("превышено время ожидания")
    else if dnsFailed then Some("не удалось разрешить имя узла")
    else if connectionFailed then Some("не удалось установить соединение")
    else
      val lines = TextTools.lines(stderr)
      if lines.isEmpty then
        if exitCode != 0 then Some(s"код завершения curl: $exitCode") else None
      else Some(lines.head)
