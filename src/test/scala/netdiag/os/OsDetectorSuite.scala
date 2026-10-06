package netdiag.os

class OsDetectorSuite extends munit.FunSuite:

  test("список утилит соответствует заданию для Windows") {
    assertEquals(OsDetector.requiredTools, List("ipconfig", "ping", "nslookup", "tracert", "curl"))
  }

  test("сведения об интерфейсах собираются командой ipconfig /all") {
    assertEquals(OsDetector.interfaceCommand, ("ipconfig", List("/all")))
  }

  test("аргументы ping соответствуют примеру из задания") {
    assertEquals(OsDetector.pingArguments("192.168.1.1", 10, 2000), List("-n", "10", "-w", "2000", "192.168.1.1"))
  }

  test("nslookup вызывается с именем узла") {
    assertEquals(OsDetector.dnsArguments("example.com"), List("example.com"))
  }

  test("tracert вызывается без разрешения имён и с ограничением переходов") {
    assertEquals(OsDetector.traceArguments("example.com", 20), List("-d", "-h", "20", "-w", "1000", "example.com"))
  }

  test("curl запрашивает только заголовки и помечает служебную строку") {
    val arguments = OsDetector.httpArguments("https://example.com", 10)
    assertEquals(arguments.head, "--silent")
    assert(arguments.contains("--head"), "ожидался запрос заголовков")
    assert(arguments.contains("--location"), "ожидалась поддержка перенаправлений")
    assert(arguments.contains("https://example.com"), "ожидался адрес ресурса")
    val writeOutIndex = arguments.indexWhere(part => part.startsWith(OsDetector.CurlMarker))
    assert(writeOutIndex >= 0, "ожидалась служебная строка с меткой")
    assert(arguments(writeOutIndex).contains("code=%{http_code}"), "ожидался код ответа")
    assert(arguments(writeOutIndex).contains("time=%{time_total}"), "ожидалось время выполнения")
  }

  test("платформа определяется как Windows") {
    assert(OsDetector.isWindows, "тесты выполняются в Windows")
    assertEquals(OsDetector.platformDescription, "windows")
    assertEquals(OsDetector.unsupportedSystemMessage, None)
  }
