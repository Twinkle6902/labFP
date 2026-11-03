package netdiag.report

import java.nio.file.Files
import netdiag.analysis.ConclusionEngine
import netdiag.analysis.EngineFixtures.*
import netdiag.log.Logger
import netdiag.model.*

/** Тесты текстового отчёта. */
class ReportBuilderSuite extends munit.FunSuite:

  private val logger = Logger.disabled

  /** Запуск со всеми видами проверок и предупреждениями. */
  private def sampleSession(): DiagnosticSession =
    val checks = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 3, lossPercent = 25.0, avgMs = Some(96L), status = CheckStatus.Warning),
      dns("example.com", true),
      http("https://example.com", true, Some(200)),
      trace(true, 3, CheckStatus.Success)
    )
    session(1, checks, ConclusionEngine.build(checks, thresholds))

  test("отчёт содержит все требуемые разделы") {
    val text = ReportBuilder.build(sampleSession()).mkString("\n")
    val required = List(
      "Отчёт о диагностике сети",
      "Время запуска",
      "Использованный профиль",
      "Конфигурация сетевых интерфейсов",
      "Адрес шлюза: 192.168.3.1",
      "Результаты проверки доступности (ping)",
      "Результаты проверки DNS",
      "Результаты проверки веб-ресурсов",
      "Трассировка маршрута",
      "Итоговое заключение",
      "Предупреждения"
    )
    for title <- required do assert(text.contains(title), s"в отчёте нет раздела '$title':\n$text")
  }

  test("отчёт содержит результаты ping с потерями и задержкой") {
    val text = ReportBuilder.build(sampleSession()).mkString("\n")
    assert(text.contains("1.1.1.1"), text)
    assert(text.contains("Потеряно: 25 %"), text)
    assert(text.contains("Средняя задержка: 96 мс"), text)
  }

  test("неполные результаты выделяются отдельным разделом") {
    val base = sampleSession()
    val incomplete = base.copy(checks =
      base.checks.map(check =>
        check match
          case result: TraceResult => result.copy(complete = false)
          case other               => other
      )
    )
    val text = ReportBuilder.build(incomplete).mkString("\n")
    assert(text.contains("Неполные результаты"), text)
    assert(text.contains("часть результатов неполная"), text)
    assert(text.contains("trace"), "нужно указать неполные проверки")
  }

  test("необработанный вывод утилит приводится в отдельном разделе") {
    val base = sampleSession()
    val withRaw = base.copy(checks =
      base.checks.map(check =>
        check match
          case result: PingResult => result.copy(rawOutput = "Статистика Ping для 1.1.1.1:\n    Пакетов: 4")
          case other              => other
      )
    )
    val text = ReportBuilder.build(withRaw).mkString("\n")
    assert(text.contains("Необработанный вывод утилит"), text)
    assert(text.contains("Пакетов: 4"), text)
  }

  test("заключение и его признаки попадают в отчёт") {
    val text = ReportBuilder.build(sampleSession()).mkString("\n")
    assert(text.contains("Предполагаемая проблема:"), text)
    assert(text.contains("Признаки:"), text)
  }

  test("предупреждения запуска выводятся вместе с предупреждениями проверок") {
    val base = sampleSession()
    val withWarnings = base.copy(warnings = List("предупреждение запуска"))
    val text = ReportBuilder.build(withWarnings).mkString("\n")
    assert(text.contains("предупреждение запуска"), text)
  }

  private def saveReport(directory: java.nio.file.Path, session: DiagnosticSession): java.nio.file.Path =
    ReportBuilder.save(directory, session, logger) match
      case Right(path)  => path
      case Left(error)  => fail(s"не удалось сохранить отчёт: ${error.describe.mkString("; ")}")

  test("отчёт сохраняется в файл") {
    val directory = Files.createTempDirectory("netdiag-report")
    val path = saveReport(directory, sampleSession())
    assert(Files.exists(path), s"файл отчёта не создан: $path")
    val text = String(Files.readAllBytes(path), java.nio.charset.StandardCharsets.UTF_8)
    assert(text.contains("Итоговое заключение"), text.take(500))
    Files.deleteIfExists(path)
    Files.deleteIfExists(directory)
  }

  test("имя файла отчёта содержит номер запуска") {
    val directory = Files.createTempDirectory("netdiag-report")
    val path = saveReport(directory, sampleSession().copy(id = 42))
    assert(path.getFileName.toString.contains("42"), path.getFileName.toString)
    Files.deleteIfExists(path)
    Files.deleteIfExists(directory)
  }

  test("минимальный запуск: только интерфейс") {
    val checks = buildChecks(interfaces(true, true, CheckStatus.Success))
    val text = ReportBuilder.build(session(1, checks, conclusion(ConclusionKind.Healthy))).mkString("\n")
    assert(text.contains("Конфигурация сетевых интерфейсов"), text)
    assert(!text.contains("Трассировка маршрута"), "раздел трассировки не нужен, если её не было")
    assert(!text.contains("Неполные результаты"), "все проверки полные, раздел не нужен")
  }
