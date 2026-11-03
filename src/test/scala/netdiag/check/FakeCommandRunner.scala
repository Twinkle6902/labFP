package netdiag.check

import java.time.Instant
import netdiag.process.{CommandResult, CommandRunner, ToolReport, ToolStatus}

/**
 * Подставной запуск внешних процессов для тестов.
 * Ответ подбирается по имени программы и цели проверки
 * (последнему аргументу команды) и запоминается в calls.
 */
class FakeCommandRunner(responses: Map[String, CommandResult]) extends CommandRunner:

  /** Выполненные команды в порядке вызовов. */
  val calls: scala.collection.mutable.ListBuffer[String] = scala.collection.mutable.ListBuffer.empty

  def run(program: String, arguments: List[String], timeoutMilliseconds: Long): CommandResult =
    val key = FakeCommandRunner.key(program, arguments)
    calls += key
    responses.get(key) match
      case Some(result) => result
      case None         => FakeCommandRunner.result(key, "")

object FakeCommandRunner:

  /** Ключ ответа: программа и цель проверки. */
  def key(program: String, arguments: List[String]): String =
    val target = if arguments.isEmpty then "" else arguments.last
    s"$program $target"

  def result(
      command: String,
      output: String,
      exitCode: Option[Int] = Some(0),
      timedOut: Boolean = false,
      startError: Option[String] = None
  ): CommandResult =
    val now = Instant.now()
    CommandResult(
      program = command,
      arguments = List.empty,
      exitCode = exitCode,
      stdout = output,
      stderr = "",
      timedOut = timedOut,
      startError = startError,
      startedAt = now,
      finishedAt = now
    )

  /** Отчёт об утилитах: все перечисленные считаются найденными. */
  def tools(names: List[String]): ToolReport =
    ToolReport(names.map(name => ToolStatus(name, true, Some(s"C:\\Windows\\System32\\$name.exe"))))

  /** Отчёт об утилитах, где часть утилит не найдена. */
  def toolsWithout(names: List[String], missing: List[String]): ToolReport =
    ToolReport(names.map(name =>
      if missing.contains(name) then ToolStatus(name, false, None)
      else ToolStatus(name, true, Some(s"C:\\Windows\\System32\\$name.exe"))
    ))
