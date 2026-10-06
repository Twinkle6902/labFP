package netdiag.report

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import netdiag.log.Logger
import netdiag.model.DiagnosticSession

//текстовый отчёт по одной диагностике
object ReportBuilder:

  private val timeFormat = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.systemDefault())

  def build(session: DiagnosticSession): List[String] =
    val sections = List.newBuilder[List[String]]
    sections += header(session)
    sections += interfaceSection(session)
    sections += pingSection(session)
    sections += dnsSection(session)
    sections += httpSection(session)
    sections += traceSection(session)
    sections += conclusionSection(session)
    sections += warningSection(session)
    sections += completenessSection(session)
    sections += rawOutputSection(session)
    val result = List.newBuilder[String]
    for part <- sections.result() do
      if part.nonEmpty then result ++= part
    result.result()

  //сохранение отчёта 
  def save(directory: Path, session: DiagnosticSession, logger: Logger): Path =
    val fileName = s"diagnostic-${session.id}-${timeFormat.format(session.startedAt).replace(":", "-")}.txt"
    val path = directory.resolve(fileName)
    try
      Files.createDirectories(directory)
      val text = build(session).mkString(System.lineSeparator(), System.lineSeparator(), "")
      Files.write(path, text.getBytes(StandardCharsets.UTF_8))
      logger.info(s"Отчёт сохранён: $path")
      path
    catch
      case _: Exception =>
        throw HistoryException(s"не удалось сохранить отчёт: $path")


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
    val pings = session.gatewayPings ++ session.externalPings
    if pings.isEmpty then List.empty
    else
      val rows = List.newBuilder[String]
      for ping <- pings do
        rows += s"  [${ping.status.label}] ${ping.kind.label} ${ping.target}"
        for line <- ping.describe do rows += s"    $line"
        rows += ""
      section("Результаты проверки доступности (ping)", rows.result().dropRight(1))

  private def dnsSection(session: DiagnosticSession): List[String] =
    if session.dnsResults.isEmpty then List.empty
    else
      val rows = List.newBuilder[String]
      for result <- session.dnsResults do
        rows += s"  [${result.status.label}] ${result.target}"
        for line <- result.describe do rows += s"    $line"
        rows += ""
      section("Результаты проверки DNS", rows.result().dropRight(1))

  private def httpSection(session: DiagnosticSession): List[String] =
    if session.httpResults.isEmpty then List.empty
    else
      val rows = List.newBuilder[String]
      for result <- session.httpResults do
        rows += s"  [${result.status.label}] ${result.target}"
        for line <- result.describe do rows += s"    $line"
        rows += ""
      section("Результаты проверки веб-ресурсов", rows.result().dropRight(1))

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
    val rows = List.newBuilder[String]
    for check <- session.checks do
      if check.rawOutput.trim.nonEmpty then
        rows += s"  --- ${check.checkType.label} ${check.target} ---"
        for line <- check.rawOutput.linesIterator.toList do rows += s"    $line"
        rows += ""
    if rows.result().isEmpty then List.empty
    else section("Необработанный вывод утилит", rows.result().dropRight(1))

  private def section(title: String, lines: List[String]): List[String] =
    List(title, "-" * title.length) ++ lines ++ List("")
