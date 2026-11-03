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

  def parse(stdout: String, stderr: String, exitCode: Option[Int]): HttpInfo =
    val markerLine = findMarkerLine(stdout)
    val allErrors = stdout + "\n" + stderr
    val code = readInt(markerLine, "code")
    val timeSeconds = readDouble(markerLine, "time")
    val connectSeconds = readDouble(markerLine, "connect")
    val redirects = readInt(markerLine, "redirects").getOrElse(0)
    val url = readString(markerLine, "url").filter(value => value.nonEmpty)
    val sslVerify = readInt(markerLine, "ssl")

    val timedOut = TextTools.containsAny(allErrors, timeoutWords) || exitCode.contains(28)
    val connectionFailed =
      TextTools.containsAny(allErrors, connectionWords) || exitCode.contains(7)
    val dnsFailed = TextTools.containsAny(allErrors, dnsWords) || exitCode.contains(6)
    val tlsProblem =
      sslVerify.exists(value => value != 0) || TextTools.containsAny(stderr.toLowerCase, tlsErrorWords)

    val elapsed = timeSeconds
      .map(seconds => (seconds * 1000.0).toLong)
      .getOrElse(0L)

    val connected = code.isDefined || connectSeconds.exists(value => value > 0.0)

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
    TextTools.lines(stdout).find(line => line.contains(OsDetector.CurlMarker))

  private def fieldValue(line: String, name: String): Option[String] =
    val markerPosition = line.indexOf(OsDetector.CurlMarker)
    if markerPosition < 0 then None
    else
      val rest = line.drop(markerPosition + OsDetector.CurlMarker.length)
      rest.trim.split("\\s+").toList
        .find(part => part.startsWith(name + "="))
        .map(part => part.drop(name.length + 1))

  private def readString(line: Option[String], name: String): Option[String] =
    line.flatMap(text => fieldValue(text, name))

  private def readInt(line: Option[String], name: String): Option[Int] =
    readString(line, name).flatMap(value => value.trim.toIntOption)

  private def readDouble(line: Option[String], name: String): Option[Double] =
    readString(line, name).flatMap(value => value.trim.toDoubleOption)

  private def findErrorMessage(
      stderr: String,
      exitCode: Option[Int],
      timedOut: Boolean,
      connectionFailed: Boolean,
      dnsFailed: Boolean
  ): Option[String] =
    if timedOut then Some("превышено время ожидания")
    else if dnsFailed then Some("не удалось разрешить имя узла")
    else if connectionFailed then Some("не удалось установить соединение")
    else
      TextTools.lines(stderr).headOption
        .orElse(exitCode.filter(code => code != 0).map(code => s"код завершения curl: $code"))
