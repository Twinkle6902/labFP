package netdiag.analysis

import java.time.Instant
import netdiag.check.DiagnosticChecks
import netdiag.model.*

/** Готовые результаты проверок для проверки заключений. */
object EngineFixtures:

  val thresholds = netdiag.config.Thresholds(
    warningLatencyMilliseconds = 100,
    criticalLatencyMilliseconds = 300,
    warningPacketLossPercent = 5.0,
    criticalPacketLossPercent = 20.0,
    warningHttpTimeMilliseconds = 2000
  )

  val tools = netdiag.check.FakeCommandRunner.tools(netdiag.os.OsDetector.requiredTools)

  private val now = Instant.now()

  /** Результат проверки интерфейсов с нужными признаками. */
  def interfaces(activeWithIp: Boolean, defaultRoute: Boolean, status: CheckStatus): InterfaceResult =
    val addresses = if activeWithIp then List("192.168.3.2") else List.empty
    InterfaceResult(
      tool = "ipconfig",
      startedAt = now,
      finishedAt = now,
      exitCode = Some(0),
      status = status,
      interfaces = List(InterfaceInfo("Ethernet", "Realtek", true, addresses, Some("192.168.3.1"), List("192.168.3.1"))),
      gateway = Some("192.168.3.1"),
      defaultRoutePresent = defaultRoute,
      warnings = List.empty,
      complete = true,
      rawOutput = ""
    )

  def ping(
      kind: CheckType,
      target: String,
      received: Int,
      sent: Int = 4,
      lossPercent: Double = 0.0,
      avgMs: Option[Long] = Some(20L),
      status: CheckStatus = CheckStatus.Success
  ): PingResult =
    PingResult(
      kind = kind,
      target = target,
      tool = "ping",
      startedAt = now,
      finishedAt = now,
      exitCode = Some(0),
      status = status,
      sent = sent,
      received = received,
      lossPercent = lossPercent,
      minMs = avgMs,
      avgMs = avgMs,
      maxMs = avgMs,
      timeoutsInRow = if received == 0 then sent else 0,
      jitterMs = None,
      warnings = List.empty,
      complete = true,
      rawOutput = ""
    )

  def dns(
      target: String,
      resolved: Boolean,
      repeatedMatches: Option[Boolean] = Some(true),
      status: CheckStatus = CheckStatus.Success
  ): DnsResult =
    DnsResult(
      target = target,
      tool = "nslookup",
      startedAt = now,
      finishedAt = now,
      exitCode = Some(0),
      status = status,
      resolved = resolved,
      addresses = if resolved then List("93.184.216.34") else List.empty,
      server = Some("192.168.3.1"),
      timedOut = false,
      repeatedMatches = repeatedMatches,
      warnings = List.empty,
      complete = true,
      rawOutput = ""
    )

  def http(
      target: String,
      gotResponse: Boolean,
      code: Option[Int] = Some(200),
      status: CheckStatus = CheckStatus.Success
  ): HttpResult =
    HttpResult(
      target = target,
      tool = "curl",
      startedAt = now,
      finishedAt = now,
      exitCode = Some(0),
      status = status,
      connected = gotResponse,
      gotResponse = gotResponse,
      code = code,
      finalUrl = if gotResponse then Some(target) else None,
      redirects = 0,
      elapsedMs = 200L,
      tlsError = false,
      timedOut = false,
      errorMessage = None,
      warnings = List.empty,
      complete = true,
      rawOutput = ""
    )

  def trace(reachedTarget: Boolean, hopCount: Int, status: CheckStatus): TraceResult =
    val hops = List.newBuilder[TraceHop]
    for index <- 1 to hopCount do
      hops += TraceHop(index, Some(s"10.0.0.$index"), List(10L, 12L, 11L))
    TraceResult(
      target = "example.com",
      tool = "tracert",
      startedAt = now,
      finishedAt = now,
      exitCode = Some(0),
      status = status,
      hops = hops.result(),
      reachedTarget = reachedTarget,
      warnings = List.empty,
      complete = true,
      rawOutput = ""
    )

  /** Набор успешных проверок: сеть работает полностью. */
  val healthyChecks: DiagnosticChecks = buildChecks(
    interfaces(true, true, CheckStatus.Success),
    ping(CheckType.GatewayPing, "192.168.3.1", 4),
    ping(CheckType.ExternalPing, "1.1.1.1", 4),
    dns("example.com", true),
    http("https://example.com", true),
    trace(true, 8, CheckStatus.Success)
  )

  def buildChecks(results: CheckResult*): DiagnosticChecks =
    DiagnosticChecks(tools, results.toList)

  /** Запуск диагностики для сравнения. */
  def session(id: Int, checks: DiagnosticChecks, conclusion: Conclusion): DiagnosticSession =
    DiagnosticSession(
      id = id,
      startedAt = now,
      finishedAt = now.plusMillis(5000),
      profileName = "test",
      os = "Windows 11",
      checks = checks.results,
      conclusion = conclusion,
      warnings = List.empty
    )

  def conclusion(kind: ConclusionKind, title: String = "проблема"): Conclusion =
    Conclusion(kind, title, List("признак"), List("рекомендация"))
