package netdiag.analysis

import netdiag.check.DiagnosticChecks
import netdiag.model.*

/** Тесты формирования предполагаемого заключения. */
class ConclusionEngineSuite extends munit.FunSuite:

  import EngineFixtures.*

  private def build(checks: DiagnosticChecks): Conclusion =
    ConclusionEngine.build(checks, thresholds)

  test("всё в порядке — проблем не обнаружено") {
    val conclusion = build(healthyChecks)
    assertEquals(conclusion.kind, ConclusionKind.Healthy)
    assert(conclusion.recommendations.isEmpty, "при отсутствии проблем рекомендации не нужны")
    assert(conclusion.details.exists(_.contains("1.1.1.1")), s"ожидались подробности о ping: ${conclusion.details}")
    assert(conclusion.details.exists(_.contains("example.com")), "ожидались подробности о DNS и HTTP")
  }

  test("нет активного интерфейса с адресом") {
    val data = buildChecks(interfaces(false, true, CheckStatus.Failed))
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.NoInterfaceConfigured)
    assert(conclusion.details.exists(_.contains("IP-адрес")), conclusion.details.mkString("; "))
    assert(conclusion.recommendations.nonEmpty, "нужны рекомендации")
  }

  test("нет маршрута по умолчанию") {
    val conclusion = build(buildChecks(interfaces(true, false, CheckStatus.Failed)))
    assertEquals(conclusion.kind, ConclusionKind.NoInterfaceConfigured)
    assert(conclusion.details.exists(_.contains("маршрут по умолчанию")), conclusion.details.mkString("; "))
  }

  test("недоступен шлюз и внешние узлы") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 0, lossPercent = 100.0, avgMs = None, status = CheckStatus.Failed),
      ping(CheckType.ExternalPing, "1.1.1.1", 0, lossPercent = 100.0, avgMs = None, status = CheckStatus.Failed),
      dns("example.com", false, None, CheckStatus.Failed),
      http("https://example.com", false, None, CheckStatus.Failed)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.GatewayUnavailable)
    assert(conclusion.details.exists(_.contains("192.168.3.1")), "ожидался адрес шлюза в признаках")
    assert(conclusion.recommendations.exists(_.contains("роутер")), conclusion.recommendations.mkString("; "))
  }

  test("шлюз работает, но доступа в интернет нет") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 0, lossPercent = 100.0, avgMs = None, status = CheckStatus.Failed),
      dns("example.com", false, None, CheckStatus.Failed),
      http("https://example.com", false, None, CheckStatus.Failed)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.NoInternetAccess)
    assert(conclusion.details.exists(_.contains("шлюз")), conclusion.details.mkString("; "))
  }

  test("сеть работает, но имя не разрешается") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 4),
      dns("example.com", false, None, CheckStatus.Failed),
      http("https://example.com", false, None, CheckStatus.Failed)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.PossibleDnsProblem)
    assert(conclusion.recommendations.exists(_.contains("DNS-сервер")), conclusion.recommendations.mkString("; "))
  }

  test("DNS работает, но один из сайтов недоступен") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 4),
      dns("example.com", true),
      http("https://example.com", false, None, CheckStatus.Failed),
      http("https://ya.ru", true, Some(200))
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.PossibleSiteProblem)
    assert(conclusion.details.exists(_.contains("https://example.com")), conclusion.details.mkString("; "))
    assert(conclusion.details.exists(_.contains("ya.ru")), "должен быть ресурс, который ответил, для сравнения")
  }

  test("потери пакетов и большая задержка — нестабильное соединение") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 3, lossPercent = 25.0, avgMs = Some(150L), status = CheckStatus.Warning),
      dns("example.com", true),
      http("https://example.com", true),
      trace(true, 8, CheckStatus.Success)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.UnstableConnection)
    assert(conclusion.details.exists(_.contains("25")), s"ожидались потери: ${conclusion.details}")
    assert(conclusion.details.exists(_.contains("150")), s"ожидалась задержка: ${conclusion.details}")
  }

  test("разный ответ повторного DNS-запроса — нестабильное соединение") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 4),
      dns("example.com", true, Some(false), CheckStatus.Warning)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.UnstableConnection)
    assert(conclusion.details.exists(_.contains("повторн")), conclusion.details.mkString("; "))
  }

  test("скачки задержки в трассировке — нестабильное соединение") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 4),
      dns("example.com", true),
      http("https://example.com", true),
      trace(true, 8, CheckStatus.Warning)
    )
    assertEquals(build(data).kind, ConclusionKind.UnstableConnection)
  }

  test("шлюз не отвечает, но внешние узлы доступны — вывод не делается") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "10.0.0.1", 0, lossPercent = 100.0, avgMs = None, status = CheckStatus.Failed),
      ping(CheckType.ExternalPing, "1.1.1.1", 4),
      dns("example.com", true),
      http("https://example.com", true)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.Unknown)
    assert(conclusion.details.exists(_.contains("не тот шлюз")), conclusion.details.mkString("; "))
    assert(conclusion.title.contains("не удалось"), conclusion.title)
  }

  test("нет данных об интерфейсах — вывод не делается") {
    val data = buildChecks(
      ping(CheckType.ExternalPing, "1.1.1.1", 4),
      dns("example.com", true)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.Unknown)
    assert(conclusion.details.exists(_.contains("интерфейс")), conclusion.details.mkString("; "))
  }

  test("предупреждения без сбоев дают осторожное заключение") {
    val data = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 4, lossPercent = 0.0, status = CheckStatus.Warning),
      dns("example.com", true),
      http("https://example.com", true, Some(503), CheckStatus.Warning)
    )
    val conclusion = build(data)
    assertEquals(conclusion.kind, ConclusionKind.Unknown)
    assert(conclusion.recommendations.exists(_.contains("повторите")), conclusion.recommendations.mkString("; "))
  }

  test("утилиты отсутствуют: заключение не выдаётся") {
    val unavailable = interfaces(true, true, CheckStatus.Unavailable)
    val conclusion = build(buildChecks(unavailable))
    assertEquals(conclusion.kind, ConclusionKind.Unknown)
  }

  test("пустой набор проверок") {
    val conclusion = build(buildChecks())
    assertEquals(conclusion.kind, ConclusionKind.Unknown)
    assert(conclusion.title.contains("не выполнялись"), conclusion.title)
  }

  test("заключение описывается строками для вывода") {
    val text = build(healthyChecks).describe.mkString("\n")
    assert(text.contains("Предполагаемая проблема:"), text)
    assert(text.contains("Признаки:"), text)
  }

  test("проблемное заключение содержит раздел рекомендаций") {
    val data = buildChecks(interfaces(false, false, CheckStatus.Failed))
    val text = build(data).describe.mkString("\n")
    assert(text.contains("Рекомендации:"), text)
  }
