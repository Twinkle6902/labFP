package netdiag.os.parsers

import netdiag.log.Logger
import netdiag.os.OsDetector
import netdiag.process.SystemCommandRunner

/**
 * Проверка парсеров на реальном выводе системных утилит Windows.
 * Тесты требуют установленных утилит и сети, поэтому по умолчанию
 * не выполняются: снять признак ignore, чтобы запустить вручную.
 */
class RealOutputSuite extends munit.FunSuite:

  private val runner = new SystemCommandRunner(Logger.disabled)

  test("ipconfig: интерфейсы, адреса и шлюз".ignore) {
    val (program, arguments) = OsDetector.interfaceCommand
    val parsed = IpConfigParser.parse(runner.run(program, arguments, 30000).stdout)
      .getOrElse(fail("вывод ipconfig должен распознаваться"))
    println(s"адаптеров: ${parsed.interfaces.size}, шлюз: ${parsed.gateway}")
    for info <- parsed.interfaces do
      println(s"  ${info.name}: активен=${info.active} адреса=${info.ipv4Addresses} шлюз=${info.gateway}")
    assert(parsed.interfaces.nonEmpty, "адаптеры должны быть найдены")
  }

  test("ping: успешный ответ".ignore) {
    val result = runner.run("ping", OsDetector.pingArguments("1.1.1.1", 4, 2000), 20000)
    println(PingParser.parse(result.stdout))
    assert(PingParser.parse(result.stdout).isRight, "вывод ping должен распознаваться")
  }

  test("ping: потери пакетов".ignore) {
    val result = runner.run("ping", OsDetector.pingArguments("10.255.255.255", 4, 2000), 20000)
    println(PingParser.parse(result.allOutput))
    assert(PingParser.parse(result.allOutput).isRight, "вывод ping должен распознаваться")
  }

  test("nslookup: разрешение имени".ignore) {
    val result = runner.run("nslookup", OsDetector.dnsArguments("example.com"), 20000)
    println(NsLookupParser.parse(result.allOutput))
    assert(NsLookupParser.parse(result.allOutput).resolved, "имя должно разрешаться")
  }

  test("nslookup: несуществующее имя".ignore) {
    val result = runner.run("nslookup", OsDetector.dnsArguments("no-such-host-xyz-12345.invalid"), 20000)
    println(NsLookupParser.parse(result.allOutput))
    assert(!NsLookupParser.parse(result.allOutput).resolved, "несуществующее имя не должно разрешаться")
  }

  test("tracert: маршрут до узла".ignore) {
    val result = runner.run("tracert", OsDetector.traceArguments("example.com", 15), 60000)
    println(TracertParser.parse(result.allOutput))
    assert(TracertParser.parse(result.allOutput).isRight, "вывод tracert должен распознаваться")
  }

  test("curl: успешный запрос".ignore) {
    val result = runner.run("curl", OsDetector.httpArguments("https://example.com", 20), 30000)
    println(CurlParser.parse(result.stdout, result.stderr, result.exitCode))
    assertEquals(result.exitCode, Some(0), "запрос должен выполниться")
  }

  test("curl: ошибка сертификата".ignore) {
    val result = runner.run("curl", OsDetector.httpArguments("https://self-signed.badssl.com", 20), 30000)
    val info = CurlParser.parse(result.stdout, result.stderr, result.exitCode)
    println(info)
    assert(info.tlsError, "ожидалось распознавание ошибки сертификата")
  }
