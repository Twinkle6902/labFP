package netdiag.log

import java.io.{BufferedWriter, PrintWriter, StringWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

enum LogLevel:
  case Info
  case Warn
  case Error

  def label: String = this match
    case Info  => "INFO"
    case Warn  => "WARN"
    case Error => "ERROR"

object LogSanitizer:

  private val sensitiveWords = List(
    "password", "passwd", "pwd", "secret", "authorization", "bearer",
    "api_key", "apikey", "token", "credential", "пароль", "логин"
  )

  private val maxLength = 1000

  def containsSensitiveData(text: String): Boolean =
    val lower = text.toLowerCase
    var found = false
    for word <- sensitiveWords do
      if lower.contains(word) then found = true
    found

  def sanitize(text: String): String =
    val clean =
      if containsSensitiveData(text) then
        "[скрыто: сообщение может содержать конфиденциальные данные]"
      else
        hideUrlCredentials(text)

    if clean.length > maxLength then clean.take(maxLength) + "… [обрезано]"
    else clean

  private def hideUrlCredentials(text: String): String =
    val parts = text.split("://", -1)
    if parts.length < 2 then text
    else
      val result = List.newBuilder[String]
      result += parts(0)
      for index <- 1 until parts.length do
        val part = parts(index)
        val atPosition = part.indexOf('@')
        val colonPosition = part.indexOf(':')
        if atPosition > 0 && colonPosition > 0 && colonPosition < atPosition then
          result += "***" + part.substring(atPosition)
        else
          result += part
      result.result().mkString("://")

class Logger private (
    val file: Option[Path],
    private val writer: Option[BufferedWriter],
    private val fallbackToError: Boolean
):

  private val formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  def isEnabled: Boolean = writer.isDefined

  def info(message: String): Unit = write(LogLevel.Info, message)

  def warn(message: String): Unit = write(LogLevel.Warn, message)

  def error(message: String): Unit = write(LogLevel.Error, message)

  def error(message: String, throwable: Throwable): Unit =
    val buffer = new StringWriter()
    val printWriter = new PrintWriter(buffer)
    throwable.printStackTrace(printWriter)
    printWriter.flush()
    val trace = buffer.toString.linesIterator.map(line => "    " + line).mkString("\n")
    write(LogLevel.Error, s"$message\n$trace")

  def close(): Unit =
    writer match
      case Some(open) =>
        try open.close()
        catch case _: Exception => ()
      case None => ()

  private def write(level: LogLevel, message: String): Unit =
    val safeMessage = LogSanitizer.sanitize(message)
    val line = s"${LocalDateTime.now().format(formatter)} ${level.label.padTo(6, ' ')} $safeMessage"
    writer match
      case Some(open) =>
        try
          open.write(line)
          open.newLine()
          open.flush()
        catch case _: Exception => ()
      case None =>
        if fallbackToError then System.err.println(line)

object Logger:

  def create(path: Path): Logger =
    try
      val parent = path.getParent
      if parent != null then Files.createDirectories(parent)
      val writer = Files.newBufferedWriter(
        path,
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.WRITE,
        StandardOpenOption.APPEND
      )
      Logger(Some(path), Some(writer), false)
    catch
      case _: Exception =>
        System.err.println(s"Не удалось открыть файл журнала: $path")
        Logger(None, None, true)

  def disabled: Logger = Logger(None, None, false)
