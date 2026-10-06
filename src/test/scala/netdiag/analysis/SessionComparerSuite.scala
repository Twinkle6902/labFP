package netdiag.analysis

import netdiag.model.*

/** Тесты сравнения двух запусков диагностики. */
class SessionComparerSuite extends munit.FunSuite:

  import EngineFixtures.*

  /** Запуск с заданными потерями, задержкой и состоянием проверок. */
  private def sample(
      id: Int,
      lossPercent: Double,
      avgMs: Long,
      dnsOk: Boolean = true,
      httpOk: Boolean = true,
      hopCount: Int = 8,
      kind: ConclusionKind = ConclusionKind.Healthy
  ): DiagnosticSession =
    val externalStatus =
      if lossPercent >= 20.0 then CheckStatus.Failed
      else if lossPercent > 0.0 then CheckStatus.Warning
      else CheckStatus.Success
    val received = math.max(0, 4 - math.round(lossPercent / 25.0).toInt)
    val checks = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", received, lossPercent = lossPercent, avgMs = Some(avgMs), status = externalStatus),
      dns("example.com", dnsOk, None, if dnsOk then CheckStatus.Success else CheckStatus.Failed),
      http("https://example.com", httpOk, if httpOk then Some(200) else None,
        if httpOk then CheckStatus.Success else CheckStatus.Failed),
      trace(true, hopCount, CheckStatus.Success)
    )
    val built = ConclusionEngine.build(checks, thresholds)
    session(id, checks, if kind == ConclusionKind.Healthy then built else conclusion(kind, "заглушка"))

  test("таблица сравнения содержит основные показатели") {
    val first = sample(12, 2.0, 34L)
    val second = sample(15, 2.0, 34L)
    val text = SessionComparer.compare(first, second).lines.mkString("\n")
    assert(text.contains("Сравнение диагностик 12 и 15:"), text)
    assert(text.contains("Потери до шлюза"), text)
    assert(text.contains("Потери до внешнего узла"), text)
    assert(text.contains("Средняя задержка"), text)
    assert(text.contains("DNS"), text)
    assert(text.contains("HTTP"), text)
    assert(text.contains("Количество переходов"), text)
    assert(text.contains("Заключение"), text)
    assert(text.contains("34 мс"), text)
    assert(text.contains("8"), text)
  }

  test("одинаковые запуски: изменений нет") {
    val comparison = SessionComparer.compare(sample(1, 0.0, 20L), sample(2, 0.0, 20L))
    assertEquals(comparison.changes, Nil)
    assert(!comparison.changed, "изменений быть не должно")
    assert(
      comparison.describe.contains("  - существенных изменений не обнаружено"),
      comparison.describe.mkString("\n")
    )
  }

  test("ухудшение качества внешнего соединения") {
    val comparison = SessionComparer.compare(sample(12, 2.0, 34L), sample(15, 18.0, 96L))
    assert(comparison.changed, "ожидались изменения")
    assert(
      comparison.changes.exists(line => line.contains("внешнего узла") && line.contains("ухудшилось")),
      comparison.changes.mkString("; ")
    )
    assert(
      comparison.changes.exists(line => line.contains("задержка выросла")),
      comparison.changes.mkString("; ")
    )
    assert(comparison.describe.exists(line => line == "Изменение:"), "нужен раздел изменения")
  }

  test("улучшение качества внешнего соединения") {
    val comparison = SessionComparer.compare(sample(12, 25.0, 120L), sample(15, 0.0, 30L))
    assert(
      comparison.changes.exists(line => line.contains("улучшилось")),
      comparison.changes.mkString("; ")
    )
    assert(
      comparison.changes.exists(line => line.contains("задержка снизилась")),
      comparison.changes.mkString("; ")
    )
  }

  test("небольшие колебания не считаются изменением") {
    val comparison = SessionComparer.compare(sample(12, 2.0, 34L), sample(15, 3.0, 36L))
    assertEquals(comparison.changes, Nil)
  }

  test("появилась ошибка DNS") {
    val comparison = SessionComparer.compare(sample(12, 0.0, 20L), sample(15, 0.0, 20L, dnsOk = false))
    assert(
      comparison.changes.exists(line => line.contains("DNS") && line.contains("ошибка")),
      comparison.changes.mkString("; ")
    )
  }

  test("веб-ресурс перестал отвечать") {
    val comparison = SessionComparer.compare(sample(12, 0.0, 20L), sample(15, 0.0, 20L, httpOk = false))
    assert(
      comparison.changes.exists(line => line.contains("HTTP") && line.contains("перестал отвечать")),
      comparison.changes.mkString("; ")
    )
  }

  test("изменилось количество переходов и заключение") {
    val comparison = SessionComparer.compare(
      sample(12, 0.0, 20L, hopCount = 8),
      sample(15, 0.0, 20L, hopCount = 12, kind = ConclusionKind.UnstableConnection)
    )
    assert(
      comparison.changes.exists(line => line.contains("маршрут изменился") && line.contains("12")),
      comparison.changes.mkString("; ")
    )
    assert(
      comparison.changes.exists(line => line.contains("заключение изменилось")),
      comparison.changes.mkString("; ")
    )
  }

  test("сравнение запусков без трассировки и внешних узлов") {
    val empty = buildChecks(interfaces(true, true, CheckStatus.Success))
    val first = session(1, empty, conclusion(ConclusionKind.Unknown, "нет данных"))
    val second = session(2, empty, conclusion(ConclusionKind.Unknown, "нет данных"))
    val text = SessionComparer.compare(first, second).lines.mkString("\n")
    assert(text.contains("нет данных"), text)
    assertEquals(SessionComparer.compare(first, second).changes, Nil)
  }
