package netdiag.check

import netdiag.config.Profile
import netdiag.log.Logger
import netdiag.model._
import netdiag.process.{CommandRunner, ToolReport}

//результаты проверок 
case class DiagnosticChecks(tools: ToolReport, results: List[CheckResult]):

  def warnings: List[String] = results.flatMap(check => check.warnings)

  def complete: Boolean = results.forall(check => check.complete)

  def interfaceResult: Option[InterfaceResult] =
    results.collectFirst { case result: InterfaceResult => result }

  def gatewayPings: List[PingResult] = pings(CheckType.GatewayPing)

  def externalPings: List[PingResult] = pings(CheckType.ExternalPing)

  def dnsResults: List[DnsResult] =
    results.collect { case result: DnsResult => result }

  def httpResults: List[HttpResult] =
    results.collect { case result: HttpResult => result }

  def traceResult: Option[TraceResult] =
    results.collectFirst { case result: TraceResult => result }

  private def pings(kind: CheckType): List[PingResult] =
    val result = List.newBuilder[PingResult]
    for check <- results do
      check match
        case ping: PingResult if ping.checkType == kind => result += ping
        case _                                          => ()
    result.result()

//выполнение проверки профиля
class CheckRunner(runner: CommandRunner, logger: Logger):

  private val interfaceCheck = new InterfaceCheck(runner, logger)
  private val pingCheck = new PingCheck(runner, logger)
  private val dnsCheck = new DnsCheck(runner, logger)
  private val httpCheck = new HttpCheck(runner, logger)
  private val traceCheck = new TraceCheck(runner, logger)


  def run(
      profile: Profile,
      tools: ToolReport = ToolAvailabilityCheck.run(logger),
      onCheck: CheckResult => Unit = _ => ()
  ): DiagnosticChecks =
    logger.info(s"Начата диагностика: profile=${profile.name}")
    val results = List.newBuilder[CheckResult]

    def add(result: CheckResult): Unit =
      results += result
      onCheck(result)

    val interfaceResult = interfaceCheck.run(profile, tools)
    add(interfaceResult)

    // шлюз берётся из профиля, а при значении auto из ipconfig.
    val gatewayTarget = interfaceResult.gateway
    gatewayTarget match
      case Some(address) =>
        add(pingCheck.run(CheckType.GatewayPing, address, profile, tools))
      case None =>
        logger.warn("Адрес шлюза не определён, проверка шлюза пропущена")
        add(gatewaySkipped(profile))

    for target <- profile.externalIpTargets do
      add(pingCheck.run(CheckType.ExternalPing, target, profile, tools))

    for name <- profile.dnsNames do
      add(dnsCheck.run(name, tools))

    for url <- profile.httpTargets do
      add(httpCheck.run(url, profile.thresholds.warningHttpTimeMilliseconds, tools))

    val traceTarget = profile.traceTarget.trim
    if traceTarget.isEmpty then logger.warn("Узел для трассировки не задан, проверка пропущена")
    else add(traceCheck.run(traceTarget, profile, tools))

    val checkList = results.result()
    logger.info(s"Диагностика завершена: выполнено проверок=${checkList.size}")
    DiagnosticChecks(tools, checkList)

  //проверка шлюза, которую невозможно выполнить без адреса шлюза
  private def gatewaySkipped(profile: Profile): PingResult =
    logger.warn("Проверка шлюза недоступна: адрес шлюза не определён")
    val now = java.time.Instant.now()
    PingResult(
      kind = CheckType.GatewayPing,
      target = "шлюз",
      tool = "ping",
      startedAt = now,
      finishedAt = now,
      exitCode = -1,
      status = CheckStatus.Unavailable,
      sent = 0,
      received = 0,
      lossPercent = 0.0,
      minMs = None,
      avgMs = None,
      maxMs = None,
      timeoutsInRow = 0,
      jitterMs = None,
      warnings = List("Адрес шлюза не определён: проверка шлюза невозможна"),
      complete = false,
      rawOutput = ""
    )
