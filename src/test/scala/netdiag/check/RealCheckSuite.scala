package netdiag.check

import netdiag.log.Logger
import netdiag.os.OsDetector
import netdiag.process.SystemCommandRunner

/**
 * Проверки на реальных утилитах Windows.
 * Тесты не входят в обычный запуск: они требуют сети и прав администратора,
 * поэтому по умолчанию отключены.
 *
 * Запуск: sbt -batch "testOnly netdiag.check.RealCheckSuite -- --ignored"
 */
class RealCheckSuite extends munit.FunSuite:

  private val logger = Logger.disabled

  /** Профиль с короткими таймаутами, чтобы проверка не задерживалась. */
  private val realProfile = CheckFixtures.profile.copy(
    gateway = "auto",
    externalIpTargets = List("1.1.1.1", "8.8.8.8"),
    dnsNames = List("example.com", "ya.ru"),
    httpTargets = List("https://example.com"),
    traceTarget = "example.com",
    pingCount = 2,
    timeoutMilliseconds = 1500,
    maximumRouteHops = 8
  )

  test("утилиты Windows найдены".ignore) {
    val report = ToolAvailabilityCheck.run(logger)
    println(report.describe)
    assertEquals(report.tools.filter(tool => !tool.available).map(_.name), List.empty)
  }

  test("интерфейсы и шлюз читаются из настоящего ipconfig".ignore) {
    val result = new InterfaceCheck(new SystemCommandRunner(logger), logger).run(realProfile, ToolAvailabilityCheck.run(logger))
    println(result.describe.mkString("\n"))
    println(result.rawOutput)
    assert(result.interfaces.nonEmpty, "ожидался хотя бы один активный интерфейс")
    assert(result.gateway.isDefined, "ожидался адрес шлюза")
  }

  test("ping настоящего внешнего узла".ignore) {
    val result = new PingCheck(new SystemCommandRunner(logger), logger)
      .run(netdiag.model.CheckType.ExternalPing, "1.1.1.1", realProfile, ToolAvailabilityCheck.run(logger))
    println(result.describe.mkString("\n"))
    println(result.rawOutput)
    assert(result.complete, "вывод ping должен быть распознан")
    assertEquals(result.sent, 2)
  }

  test("настоящий запрос DNS".ignore) {
    val result = new DnsCheck(new SystemCommandRunner(logger), logger).run("example.com", ToolAvailabilityCheck.run(logger))
    println(result.describe.mkString("\n"))
    println(result.rawOutput)
    assert(result.resolved, "ожидалось разрешение имени")
    assertEquals(result.repeatedMatches, Some(true))
  }

  test("настоящий HTTP-запрос".ignore) {
    val result = new HttpCheck(new SystemCommandRunner(logger), logger)
      .run("https://example.com", realProfile.thresholds.warningHttpTimeMilliseconds, ToolAvailabilityCheck.run(logger))
    println(result.describe.mkString("\n"))
    println(result.rawOutput)
    assert(result.gotResponse, "ожидался ответ сервера")
  }

  test("настоящая трассировка маршрута".ignore) {
    val result = new TraceCheck(new SystemCommandRunner(logger), logger).run("example.com", realProfile, ToolAvailabilityCheck.run(logger))
    println(result.describe.mkString("\n"))
    println(result.rawOutput)
    assert(result.hops.nonEmpty, "ожидались переходы маршрута")
  }

  test("полная диагностика на реальных утилитах".ignore) {
    val checks = new CheckRunner(new SystemCommandRunner(logger), logger).run(realProfile)
    println(checks.tools.describe.mkString("\n"))
    for result <- checks.results do
      println(s"[${result.status.label}] ${result.checkType.label}: ${result.describe.mkString(" | ")}")
    println(checks.warnings.mkString("\n"))
    // интерфейс, шлюз, два внешних узла, два имени, HTTP и трассировка
    assertEquals(checks.results.size, 8)
  }
