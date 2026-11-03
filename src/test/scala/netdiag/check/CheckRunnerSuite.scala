package netdiag.check

import netdiag.model.{CheckStatus, CheckType, PingResult}
import netdiag.os.OsDetector

/** Тесты полного запуска проверок по профилю. */
class CheckRunnerSuite extends munit.FunSuite:

  import CheckFixtures.*

  test("успешная диагностика выполняет проверки в порядке задания") {
    val fake = new FakeCommandRunner(responses())
    val seen = List.newBuilder[CheckType]
    val checks = new CheckRunner(fake, logger).run(profile, allTools, result => seen += result.checkType)

    assertEquals(
      seen.result(),
      List(
        CheckType.Interface,
        CheckType.GatewayPing,
        CheckType.ExternalPing,
        CheckType.Dns,
        CheckType.Http,
        CheckType.Trace
      )
    )
    assertEquals(
      fake.calls.toList,
      List(
        "ipconfig /all",
        "ping 192.168.1.1",
        "ping 1.1.1.1",
        "nslookup example.com",
        "nslookup example.com",
        "curl https://example.com",
        "tracert example.com"
      )
    )
    assert(checks.results.forall(result => result.status == CheckStatus.Success), "все проверки должны быть успешными")
    assert(checks.complete, "диагностика считается полной")
    assertEquals(checks.warnings.size, 1, "ожидалось одно предупреждение о пропуске в трассировке")
    assertEquals(checks.interfaceResult.flatMap(_.gateway), Some("192.168.1.1"))
    assertEquals(checks.gatewayPings.map(_.target), List("192.168.1.1"))
    assertEquals(checks.externalPings.map(_.target), List("1.1.1.1"))
    assertEquals(checks.dnsResults.map(_.target), List("example.com"))
    assertEquals(checks.httpResults.map(_.target), List("https://example.com"))
    assertEquals(checks.traceResult.map(_.target), Some("example.com"))
  }

  test("без адреса шлюза проверка шлюза помечается недоступной, остальные выполняются") {
    val text =
      """
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   Состояние носителя. . . . . . . : Включено
        |   IPv4-адрес. . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . : 0.0.0.0
        |""".stripMargin
    val fake = new FakeCommandRunner(responses(ipconfig = text))
    val checks = new CheckRunner(fake, logger).run(profile.copy(gateway = netdiag.config.Gateway.Auto), allTools)

    assertEquals(checks.gatewayPings.size, 1)
    val gateway = checks.gatewayPings.head
    assertEquals(gateway.status, CheckStatus.Unavailable)
    assertEquals(gateway.target, "шлюз")
    assertEquals(gateway.warnings, List("Адрес шлюза не определён: проверка шлюза невозможна"))
    assertEquals(checks.externalPings.map(_.status), List(CheckStatus.Success))
    assertEquals(fake.calls.contains("ping шлюз"), false, "ping для шлюза не должен запускаться")
  }

  test("пустой узел трассировки не мешает остальным проверкам") {
    val fake = new FakeCommandRunner(responses())
    val checks = new CheckRunner(fake, logger).run(profile.copy(traceTarget = None), allTools)
    assertEquals(checks.traceResult, None)
    assertEquals(checks.results.size, 5)
    assertEquals(checks.results.forall(result => result.status == CheckStatus.Success), true)
  }

  test("без утилит диагностика не падает и сообщает о недоступности") {
    val fake = new FakeCommandRunner(responses())
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("ipconfig", "ping", "nslookup", "curl", "tracert"))
    val checks = new CheckRunner(fake, logger).run(profile, tools)

    assertEquals(checks.results.size, 6)
    assert(checks.results.forall(result => result.status == CheckStatus.Unavailable), "все проверки недоступны")
    assertEquals(fake.calls.toList, List.empty, "утилиты не должны запускаться")
    assertEquals(checks.tools.missing.map(_.name).sorted, List("curl", "ipconfig", "nslookup", "ping", "tracert"))
  }

  test("частично потерянные утилиты не отменяют доступные проверки") {
    val fake = new FakeCommandRunner(responses())
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("curl"))
    val checks = new CheckRunner(fake, logger).run(profile, tools)

    assertEquals(checks.httpResults.map(_.status), List(CheckStatus.Unavailable))
    assertEquals(checks.dnsResults.map(_.status), List(CheckStatus.Success))
    assertEquals(checks.traceResult.map(_.status), Some(CheckStatus.Success))
    assertEquals(fake.calls.contains("curl https://example.com"), false, "curl не должен запускаться")
  }

  test("проблемы разных проверок собираются вместе") {
    val fake = new FakeCommandRunner(responses(ping = pingSilent, nslookup = "*** Не удалось найти example.com: Non-existent domain"))
    val checks = new CheckRunner(fake, logger).run(profile, allTools)

    val problems = checks.results.filter(result => result.status == CheckStatus.Failed)
    assertEquals(problems.map(_.checkType), List(CheckType.GatewayPing, CheckType.Dns))
    val gateway: PingResult = checks.gatewayPings.head
    assertEquals(gateway.status, CheckStatus.Failed)
    assertEquals(checks.externalPings.map(_.status), List(CheckStatus.Warning), "внешний узел без ответа — предупреждение")
    assertEquals(checks.dnsResults.head.resolved, false)
  }
