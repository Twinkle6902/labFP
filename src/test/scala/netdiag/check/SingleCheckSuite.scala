package netdiag.check

import netdiag.config.Profile
import netdiag.log.Logger
import netdiag.model.{CheckStatus, CheckType}
import netdiag.os.OsDetector
import netdiag.process.ToolReport

/** Тесты отдельных проверок на подставном выводе утилит. */
class SingleCheckSuite extends munit.FunSuite:

  import CheckFixtures.*

  private def runner(responses: Map[String, netdiag.process.CommandResult]) = new FakeCommandRunner(responses)

  // --- проверка наличия утилит ---

  test("отсутствующие утилиты перечисляются, диагностика продолжается") {
    val report = ToolAvailabilityCheck.run(logger)
    assertEquals(report.tools.map(tool => tool.name), OsDetector.requiredTools)
    assert(report.summary.contains("available="), s"ожидалась сводка: ${report.summary}")
  }

  // --- интерфейсы ---

  test("интерфейсы и шлюз читаются из ipconfig") {
    val check = new InterfaceCheck(runner(responses()), logger)
    val result = check.run(profile, allTools)
    assertEquals(result.status, CheckStatus.Success)
    assertEquals(result.gateway, Some("192.168.1.1"))
    assert(result.defaultRoutePresent, "маршрут по умолчанию должен быть найден")
    assertEquals(result.interfaces.size, 1)
    assertEquals(result.interfaces(0).ipv4Addresses, List("192.168.3.2"))
    assert(result.complete, "результат должен быть полным")
  }

  test("шлюз из профиля имеет приоритет над найденным") {
    val check = new InterfaceCheck(runner(responses()), logger)
    val result = check.run(profile, allTools)
    assertEquals(result.gateway, Some("192.168.1.1"), "шлюз взят из профиля")
  }

  test("шлюз определяется автоматически, если в профиле auto") {
    val autoProfile = profile.copy(gateway = "auto")
    val check = new InterfaceCheck(runner(responses()), logger)
    val result = check.run(autoProfile, allTools)
    assertEquals(result.gateway, Some("192.168.3.1"))
  }

  test("отсутствие маршрута по умолчанию — проблема") {
    val text =
      """
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   Состояние носителя. . . . . . . : Включено
        |   IPv4-адрес. . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . : 0.0.0.0
        |""".stripMargin
    val check = new InterfaceCheck(runner(responses(ipconfig = text)), logger)
    val result = check.run(profile.copy(gateway = "auto"), allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assert(result.warnings.exists(line => line.contains("Маршрут по умолчанию")), "ожидалось предупреждение о маршруте")
  }

  test("неопознанный вывод ipconfig сохраняется и помечается неполным") {
    val check = new InterfaceCheck(runner(responses(ipconfig = "непонятный текст")), logger)
    val result = check.run(profile, allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assert(!result.complete, "результат должен быть неполным")
    assertEquals(result.rawOutput, "непонятный текст")
    assert(result.warnings.exists(line => line.contains("не распознан")), "ожидалось предупреждение о формате")
  }

  test("без утилиты ipconfig проверка недоступна, но не падает") {
    val check = new InterfaceCheck(runner(responses()), logger)
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("ipconfig"))
    val result = check.run(profile, tools)
    assertEquals(result.status, CheckStatus.Unavailable)
    assert(!result.complete, "результат должен быть неполным")
  }

  // --- ping ---

  test("хорошее соединение: успех и пороги не превышены") {
    val check = new PingCheck(runner(responses()), logger)
    val result = check.run(CheckType.ExternalPing, "1.1.1.1", profile, allTools)
    assertEquals(result.status, CheckStatus.Success)
    assertEquals(result.received, 4)
    assertEquals(result.lossPercent, 0.0)
    assertEquals(result.avgMs, Some(22L))
    assertEquals(result.jitterMs, Some(5L))
  }

  test("критические потери пакетов — проблема") {
    val check = new PingCheck(runner(responses(ping = pingLosses)), logger)
    val result = check.run(CheckType.ExternalPing, "1.1.1.1", profile, allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assertEquals(result.lossPercent, 75.0)
    assert(
      result.warnings.contains("Обнаружены пропуски подряд: 3"),
      s"ожидалось корректное предупреждение о пропусках: ${result.warnings}"
    )
    assert(
      !result.warnings.exists(line => line.contains("timeoutsInRow")),
      "предупреждение не должно содержать внутреннее имя поля"
    )
    assert(
      result.warnings.contains("Потери пакетов: 75 % превышают порог профиля 5 %"),
      s"ожидалось сравнение с порогом профиля: ${result.warnings}"
    )
    val described = result.describe.mkString("\n")
    assert(described.contains("Состояние: нестабильное соединение"), described)
    assert(described.contains("обнаружены потери пакетов: 75 %"), described)
    assert(described.contains("пропуски пакетов подряд: 3"), described)
  }

  test("молчание шлюза — проблема, молчание внешнего узла — предупреждение") {
    val gateway = new PingCheck(runner(responses(ping = pingSilent)), logger)
    val gatewayResult = gateway.run(CheckType.GatewayPing, "192.168.1.1", profile, allTools)
    assertEquals(gatewayResult.status, CheckStatus.Failed)

    val external = new PingCheck(runner(responses(ping = pingSilent)), logger)
    val externalResult = external.run(CheckType.ExternalPing, "1.1.1.1", profile, allTools)
    assertEquals(externalResult.status, CheckStatus.Warning)
    assert(
      externalResult.warnings.exists(line => line.contains("ICMP")),
      "ожидалось предупреждение о блокировке ICMP"
    )
  }

  test("большая задержка даёт предупреждение") {
    val text =
      """
        |Статистика Ping для 1.1.1.1:
        |    Пакетов: отправлено = 4, получено = 4, потеряно = 0
        |    (0% потерь)
        |Приблизительное время приема-передачи в мс:
        |    Минимальное = 400мсек, Максимальное = 900 мсек, Среднее = 650 мсек
        |""".stripMargin
    val check = new PingCheck(runner(responses(ping = text)), logger)
    val result = check.run(CheckType.ExternalPing, "1.1.1.1", profile, allTools)
    assertEquals(result.status, CheckStatus.Warning)
    val described = result.describe.mkString("\n")
    assert(described.contains("Состояние: нестабильное соединение"), described)
    assert(described.contains("резкие скачки задержки (от 400 до 900 мс)"), described)
  }

  test("стабильный пинг с задержкой выше порога даёт предупреждение") {
    val text =
      """
        |Статистика Ping для 1.1.1.1:
        |    Пакетов: отправлено = 4, получено = 4, потеряно = 0
        |    (0% потерь)
        |Приблизительное время приема-передачи в мс:
        |    Минимальное = 200мсек, Максимальное = 200 мсек, Среднее = 200 мсек
        |""".stripMargin
    val check = new PingCheck(runner(responses(ping = text)), logger)
    val result = check.run(CheckType.ExternalPing, "1.1.1.1", profile, allTools)
    assertEquals(result.status, CheckStatus.Warning)
    assert(
      result.warnings.contains("Средняя задержка 200 мс превышает порог профиля 100 мс"),
      s"ожидалось сравнение с порогом профиля: ${result.warnings}"
    )
    val described = result.describe.mkString("\n")
    assert(described.contains("Состояние: задержка выше нормы"), described)
    assert(described.contains("средняя или максимальная задержка выше допустимой (200 мс)"), described)
  }

  test("неопознанный вывод ping помечается неполным") {
    val check = new PingCheck(runner(responses(ping = "непонятный текст")), logger)
    val result = check.run(CheckType.ExternalPing, "1.1.1.1", profile, allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assert(!result.complete, "результат должен быть неполным")
  }

  test("без утилиты ping проверка недоступна") {
    val check = new PingCheck(runner(responses()), logger)
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("ping"))
    val result = check.run(CheckType.ExternalPing, "1.1.1.1", profile, tools)
    assertEquals(result.status, CheckStatus.Unavailable)
  }

  // --- DNS ---

  test("имя разрешено, повторный запрос совпал") {
    val check = new DnsCheck(runner(responses()), logger)
    val result = check.run("example.com", allTools)
    assertEquals(result.status, CheckStatus.Success)
    assert(result.resolved, "имя должно быть разрешено")
    assertEquals(result.addresses, List("93.184.216.34"))
    assertEquals(result.server, Some("192.168.3.1"))
    assertEquals(result.repeatedMatches, Some(true))
  }

  test("разные ответы повторного запроса дают предупреждение") {
    val other =
      """
        |Сервер:  UnKnown
        |Address:  192.168.3.1
        |
        |Имя:     example.com
        |Адреса:  93.184.216.99
        |""".stripMargin
    var call = 0
    val alternating = new netdiag.process.CommandRunner:
      def run(program: String, arguments: List[String], timeoutMilliseconds: Long) =
        call += 1
        val text = if call == 1 then nslookupOk else other
        FakeCommandRunner.result(s"$program example.com", text)
    val check = new DnsCheck(alternating, logger)
    val result = check.run("example.com", allTools)
    assertEquals(result.status, CheckStatus.Warning)
    assertEquals(result.repeatedMatches, Some(false))
  }

  test("неразрешённое имя — проблема") {
    val text =
      """
        |Сервер:  UnKnown
        |Address:  192.168.3.1
        |
        |*** Не удалось найти example.com: Non-existent domain
        |""".stripMargin
    val check = new DnsCheck(runner(responses(nslookup = text)), logger)
    val result = check.run("example.com", allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assert(!result.resolved, "имя не должно считаться разрешённым")
    assertEquals(result.repeatedMatches, None, "повторный запрос не выполняется при ошибке")
  }

  test("без утилиты nslookup проверка недоступна") {
    val check = new DnsCheck(runner(responses()), logger)
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("nslookup"))
    val result = check.run("example.com", tools)
    assertEquals(result.status, CheckStatus.Unavailable)
  }

  // --- HTTP ---

  test("успешный ответ: код, время и отсутствие ошибок TLS") {
    val check = new HttpCheck(runner(responses()), logger)
    val result = check.run("https://example.com", thresholds.warningHttpTimeMilliseconds, allTools)
    assertEquals(result.status, CheckStatus.Success)
    assertEquals(result.code, Some(200))
    assertEquals(result.elapsedMs, 312L)
    assert(result.gotResponse, "ответ должен быть получен")
    assert(!result.tlsError, "ошибки TLS быть не должно")
  }

  test("код ошибки сервера — это ответ сервера, а не падение приложения") {
    val check = new HttpCheck(runner(responses(curl = curlServerError)), logger)
    val result = check.run("https://example.com", thresholds.warningHttpTimeMilliseconds, allTools)
    assertEquals(result.status, CheckStatus.Warning)
    assertEquals(result.code, Some(503))
    assert(result.complete, "результат считается полным")
  }

  test("ошибка TLS — проблема") {
    val text =
      s"${OsDetector.CurlMarker} code=000 time=0.200 connect=0.010 redirects=0 " +
      "url=https://self-signed.example ssl=60 ip=1.2.3.4"
    val check = new HttpCheck(runner(responses(curl = text)), logger)
    val result = check.run("https://example.com", thresholds.warningHttpTimeMilliseconds, allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assert(result.tlsError, "ожидалось распознавание ошибки TLS")
  }

  test("медленный ответ даёт предупреждение") {
    val text =
      "HTTP/1.1 200 OK\n" +
      s"${OsDetector.CurlMarker} code=200 time=4.500 connect=0.020 redirects=0 " +
      "url=https://example.com/ ssl=0 ip=93.184.216.34"
    val check = new HttpCheck(runner(responses(curl = text)), logger)
    val result = check.run("https://example.com", thresholds.warningHttpTimeMilliseconds, allTools)
    assertEquals(result.status, CheckStatus.Warning)
    assert(result.warnings.exists(line => line.contains("Медленный ответ")), "ожидалось предупреждение о скорости")
  }

  test("неопознанный вывод curl помечается неполным") {
    val check = new HttpCheck(runner(responses(curl = "просто текст")), logger)
    val result = check.run("https://example.com", thresholds.warningHttpTimeMilliseconds, allTools)
    assertEquals(result.status, CheckStatus.Failed)
    assert(!result.complete, "результат должен быть неполным")
  }

  test("без утилиты curl проверка недоступна") {
    val check = new HttpCheck(runner(responses()), logger)
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("curl"))
    val result = check.run("https://example.com", thresholds.warningHttpTimeMilliseconds, tools)
    assertEquals(result.status, CheckStatus.Unavailable)
  }

  // --- трассировка ---

  test("маршрут построен, цель достигнута") {
    val check = new TraceCheck(runner(responses()), logger)
    val result = check.run("example.com", profile, allTools)
    assertEquals(result.status, CheckStatus.Success)
    assert(result.reachedTarget, "цель должна считаться достигнутой")
    assertEquals(result.hops.size, 4)
    assertEquals(result.silentHops, List(3))
    assert(result.warnings.exists(line => line.contains("Переходы без ответа")), "ожидалось предупреждение о пропуске")
  }

  test("цель не достигнута — предупреждение, а не ошибка формата") {
    val text =
      """
        |Трассировка маршрута к example.com [93.184.216.34]
        |с максимальным числом прыжков 20:
        |
        |  1    <1 мс    <1 мс    <1 мс  192.168.3.1
        |  2     *        *        *     *
        |
        |""".stripMargin
    val check = new TraceCheck(runner(responses(tracert = text)), logger)
    val result = check.run("example.com", profile, allTools)
    assertEquals(result.status, CheckStatus.Warning)
    assert(!result.reachedTarget, "цель не достигнута")
    assert(result.warnings.exists(line => line.contains("не достигнута")), "ожидалось предупреждение о цели")
  }

  test("резкий скачок задержки на переходе отмечается предупреждением") {
    val text =
      """
        |Трассировка маршрута к example.com [93.184.216.34]
        |с максимальным числом прыжков 20:
        |
        |  1     1 мс     1 мс     1 мс  192.168.3.1
        |  2     2 мс     2 мс     2 мс  10.15.0.1
        |  3  1500 мс  1600 мс  1500 мс  203.0.113.18
        |  4    34 мс    35 мс    34 мс  93.184.216.34
        |""".stripMargin
    val check = new TraceCheck(runner(responses(tracert = text)), logger)
    val result = check.run("example.com", profile, allTools)
    assert(result.warnings.exists(line => line.contains("переходе 3")), s"ожидалось предупреждение о переходе 3: ${result.warnings}")
  }

  test("без утилиты tracert проверка недоступна") {
    val check = new TraceCheck(runner(responses()), logger)
    val tools = FakeCommandRunner.toolsWithout(OsDetector.requiredTools, List("tracert"))
    val result = check.run("example.com", profile, tools)
    assertEquals(result.status, CheckStatus.Unavailable)
  }
