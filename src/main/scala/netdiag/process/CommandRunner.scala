package netdiag.process

import java.io.{ByteArrayOutputStream, InputStream}
import java.nio.charset.{Charset, StandardCharsets}
import java.time.Instant
import java.util.concurrent.{FutureTask, TimeUnit}
import netdiag.log.Logger

object OutputDecoder:

  private val hints = List(
    "ttl", "sent", "received", "lost", "bytes", "adapter", "interface", "media state",
    "description", "gateway", "dns", "name", "address", "server", "tracing route",
    "мс", "отправлено", "получено", "потеряно", "адаптер", "интерфейс", "описание",
    "шлюз", "имя", "адрес", "сервер", "трассировка"
  )

  def charsetByCodePage(codePage: Int): Option[Charset] =
    codePage match
      case 65001                              => Some(StandardCharsets.UTF_8)
      case 1251                               => Some(forName("windows-1251"))
      case 1252                               => Some(forName("windows-1252"))
      case 866                                => Some(forName("IBM866"))
      case 65000 | 1200 | 1201 | 12000 | 12001 => Some(StandardCharsets.UTF_8)
      case _                                  => None

  def decode(bytes: Array[Byte]): String = decode(bytes, None)

  def decode(bytes: Array[Byte], consoleCharset: Option[Charset]): String =
    if bytes.isEmpty then ""
    else
      val texts = orderCandidates(consoleCharset)
        .distinctBy(charset => charset.name)
        .map(charset => new String(bytes, charset))
        .filterNot(text => text.contains('�'))
      texts.maxByOption(score).getOrElse(new String(bytes, StandardCharsets.UTF_8))

  private def orderCandidates(consoleCharset: Option[Charset]): List[Charset] =
    consoleCharset.toList ++ List(
      StandardCharsets.UTF_8,
      Charset.defaultCharset,
      forName("IBM866"),
      forName("windows-1251")
    )

  private def score(text: String): Int =
    val lower = text.toLowerCase
    hints.count(hint => lower.contains(hint))

  private def forName(name: String): Charset =
    try Charset.forName(name)
    catch case _: Exception => StandardCharsets.UTF_8

case class CommandResult(
    program: String,
    arguments: List[String],
    exitCode: Option[Int],
    stdout: String,
    stderr: String,
    timedOut: Boolean,
    startError: Option[String],
    startedAt: Instant,
    finishedAt: Instant
):

  def commandLine: String = (program :: arguments).mkString(" ")

  def durationMs: Long = finishedAt.toEpochMilli - startedAt.toEpochMilli

  /** Код завершения процесса; отсутствует, если процесс не завершился или не запустился. */
  def exitCodeText: String = exitCode.map(_.toString).getOrElse("нет")

  def isSuccess: Boolean = exitCode.contains(0) && !timedOut && startError.isEmpty

  def allOutput: String =
    if stderr.trim.isEmpty then stdout
    else if stdout.trim.isEmpty then stderr
    else stdout + System.lineSeparator() + stderr

  def outputLines: List[String] =
    val source = if stdout.trim.isEmpty then stderr else stdout
    source.linesIterator.map(line => line.trim).filter(line => line.nonEmpty).toList

  def describe: List[String] =
    val head = List(
      s"Команда: $commandLine",
      s"Код завершения: $exitCodeText",
      s"Время выполнения: $durationMs мс"
    )
    val time = if timedOut then List("Превышено время ожидания") else List.empty
    val error = startError match
      case Some(message) => List(s"Ошибка запуска: $message")
      case None          => List.empty
    head ++ time ++ error

trait CommandRunner:

  def run(program: String, arguments: List[String], timeoutMilliseconds: Long): CommandResult

class SystemCommandRunner(logger: Logger) extends CommandRunner:

  private var consoleCodePage: Option[Charset] = None

  def consoleCharset: Option[Charset] =
    consoleCodePage.orElse {
      val detected = detectConsoleCharset()
      consoleCodePage = detected
      detected
    }

  private def detectConsoleCharset(): Option[Charset] =
    try
      val process = new ProcessBuilder("cmd", "/c", "chcp").start()
      val bytes = readAll(process.getInputStream)
      process.waitFor(2, TimeUnit.SECONDS)
      val text = OutputDecoder.decode(bytes)
      val digits = text.filter(character => character.isDigit)
      if digits.isEmpty then None
      else
        val codePage = digits.takeWhile(character => character != ' ').toIntOption
        codePage match
          case Some(value) => OutputDecoder.charsetByCodePage(value)
          case None        => None
    catch case _: Exception => None

  def run(program: String, arguments: List[String], timeoutMilliseconds: Long): CommandResult =
    val startedAt = Instant.now()
    logger.info(s"Запуск внешней команды: ${(program :: arguments).mkString(" ")}")

    try
      val builder = new ProcessBuilder()
      builder.command((program :: arguments)*)
      val process = builder.start()

      val outTask = new FutureTask[Array[Byte]](() => readAll(process.getInputStream))
      val errTask = new FutureTask[Array[Byte]](() => readAll(process.getErrorStream))
      val outThread = new Thread(outTask, "netdiag-stdout")
      val errThread = new Thread(errTask, "netdiag-stderr")
      outThread.setDaemon(true) //если основной поток хочет завершиться то даемон потоки дадут ей это сделать
      errThread.setDaemon(true)
      outThread.start()
      errThread.start()

      val finishedInTime = process.waitFor(timeoutMilliseconds, TimeUnit.MILLISECONDS)
      var timedOut = false
      if !finishedInTime then
        timedOut = true
        process.destroyForcibly()
        process.waitFor(2, TimeUnit.SECONDS)

      val charset = consoleCharset
      val stdout = OutputDecoder.decode(waitBytes(outTask), charset)
      val stderr = OutputDecoder.decode(waitBytes(errTask), charset)
      val finishedAt = Instant.now()
      val exitCode = if timedOut then None else Some(process.exitValue())

      val result = CommandResult(
        program = program,
        arguments = arguments,
        exitCode = exitCode,
        stdout = stdout,
        stderr = stderr,
        timedOut = timedOut,
        startError = None,
        startedAt = startedAt,
        finishedAt = finishedAt
      )
      logResult(result)
      result
    catch
      case error: Exception =>
        val finishedAt = Instant.now()
        val result = CommandResult(
          program = program,
          arguments = arguments,
          exitCode = None,
          stdout = "",
          stderr = Option(error.getMessage).getOrElse(""),
          timedOut = false,
          startError = Some(error.getClass.getSimpleName),
          startedAt = startedAt,
          finishedAt = finishedAt
        )
        logger.warn(s"Не удалось запустить команду: ${result.commandLine}, причина: ${error.getMessage}")
        result

  private def logResult(result: CommandResult): Unit =
    logger.info(s"Команда завершена: ${result.commandLine}, код: ${result.exitCodeText}, время: ${result.durationMs} мс")
    if result.timedOut then
      logger.warn(s"Превышено время ожидания команды: ${result.commandLine}")

  private def waitBytes(task: FutureTask[Array[Byte]]): Array[Byte] =
    try
      task.get(2, TimeUnit.SECONDS)
    catch
      case _: Exception => Array.emptyByteArray

  private def readAll(stream: InputStream): Array[Byte] =
    val buffer = new ByteArrayOutputStream()
    val chunk = new Array[Byte](8192)
    var read = stream.read(chunk)
    while read > 0 do
      buffer.write(chunk, 0, read)
      read = stream.read(chunk)
    buffer.toByteArray
