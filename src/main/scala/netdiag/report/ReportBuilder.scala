package netdiag.report

import netdiag.effect.IO

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import netdiag.error.ReportError
import netdiag.log.Logger
import netdiag.model.DiagnosticSession

//текстовый отчёт по одной диагностике
object ReportBuilder:

  private val timeFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.systemDefault())

  def build(session: DiagnosticSession): List[String] =
    List(
      header(session),
      interfaceSection(session),
      pingSection(session),
      dnsSection(session),
      httpSection(session),
      traceSection(session),
      conclusionSection(session),
      warningSection(session),
      completenessSection(session),
      rawOutputSection(session)
    ).filter(_.nonEmpty).flatten

  //сохранение отчёта 
  def save(directory: Path, session: DiagnosticSession, logger: Logger): IO[Either[ReportError, Path]] =
    IO.delay(saveNow(directory, session, logger))

  private def saveNow(directory: Path, session: DiagnosticSession, logger: Logger): Either[ReportError, Path] =
    val fileName = s"diagnostic-${session.id}-${timeFormat.format(session.startedAt).replace(":", "-")}.txt"
    val path = directory.resolve(fileName)
    try
      Files.createDirectories(directory)
      val text = build(session).mkString(System.lineSeparator(), System.lineSeparator(), "")
      Files.write(path, text.getBytes(StandardCharsets.UTF_8))
      logger.info(s"Отчёт сохранён: $path")
      Right(path)
    catch
      case _: Exception => Left(ReportError.WriteFailed(path))


  private def header(session: DiagnosticSession): List[String] =
    section("Отчёт о диагностике сети", List(
      s"Номер запуска в истории: ${session.id}",
      s"Время запуска: ${timeFormat.format(session.startedAt)}",
      s"Время завершения: ${timeFormat.format(session.finishedAt)}",
      s"Длительность: ${session.durationMs} мс",
      s"Использованный профиль: ${session.profileName}",
      s"Система: ${session.os}"
    ))

  private def interfaceSection(session: DiagnosticSession): List[String] =
    session.interfaceResult match
      case Some(result) =>
        val gateway = result.gateway match
          case Some(address) => s"Адрес шлюза: $address"
          case None          => "Адрес шлюза: не определён"
        val rows = result.describe.map(line => s"  $line")
        section("Конфигурация сетевых интерфейсов", rows ++ List("", gateway))
      case None =>
        section("Конфигурация сетевых интерфейсов", List("  проверка интерфейсов не выполнялась"))

  private def pingSection(session: DiagnosticSession): List[String] =
    resultsSection(
      "Результаты проверки доступности (ping)",
      session.gatewayPings ++ session.externalPings,
      ping => s"  [${ping.status.label}] ${ping.kind.label} ${ping.target}"
    )

  private def dnsSection(session: DiagnosticSession): List[String] =
    resultsSection(
      "Результаты проверки DNS",
      session.dnsResults,
      result => s"  [${result.status.label}] ${result.target}"
    )

  private def httpSection(session: DiagnosticSession): List[String] =
    resultsSection(
      "Результаты проверки веб-ресурсов",
      session.httpResults,
      result => s"  [${result.status.label}] ${result.target}"
    )

  private def resultsSection[A <: netdiag.model.CheckResult](
      title: String,
      results: List[A],
      heading: A => String
  ): List[String] =
    if results.isEmpty then List.empty
    else
      val rows = results.flatMap { result =>
        heading(result) :: result.describe.map(line => s"    $line") ::: List("")
      }
      section(title, rows.dropRight(1))

  private def traceSection(session: DiagnosticSession): List[String] =
    session.traceResult match
      case Some(result) =>
        val rows = result.describe.map(line => s"  $line")
        section("Трассировка маршрута", rows)
      case None => List.empty

  private def conclusionSection(session: DiagnosticSession): List[String] =
    section("Итоговое заключение", session.conclusion.describe)

  private def warningSection(session: DiagnosticSession): List[String] =
    val warnings = session.allWarnings.distinct
    if warnings.isEmpty then section("Предупреждения", List("  нет"))
    else
      val rows = warnings.map(line => s"  - $line")
      section("Предупреждения", rows)

  private def completenessSection(session: DiagnosticSession): List[String] =
    if session.complete then List.empty
    else
      val names = session.checks.filter(check => !check.complete).map(check => check.typeLabel).distinct
      val lines = List(
        "  ВНИМАНИЕ: часть результатов неполная, вывод утилит разобран не полностью.",
        s"  Неполные проверки: ${names.mkString(", ")}",
        "  Вывод таких утилит приведён в следующем разделе."
      )
      section("Неполные результаты", lines)

  //необработанный вывод
  private def rawOutputSection(session: DiagnosticSession): List[String] =
    val rows = session.checks.filter(check => check.rawOutput.trim.nonEmpty).flatMap { check =>
      s"  --- ${check.checkType.label} ${check.target} ---" ::
        check.rawOutput.linesIterator.toList.map(line => s"    $line") ::: List("")
    }
    if rows.isEmpty then List.empty
    else section("Необработанный вывод утилит", rows.dropRight(1))

  private def section(title: String, lines: List[String]): List[String] =
    List(title, "-" * title.length) ++ lines ++ List("")
