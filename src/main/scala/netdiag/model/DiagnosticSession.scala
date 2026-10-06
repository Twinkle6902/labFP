package netdiag.model

case class DiagnosticSession(
    id: Int,
    startedAt: java.time.Instant,
    finishedAt: java.time.Instant,
    profileName: String,
    os: String,
    checks: List[CheckResult],
    conclusion: Conclusion,
    warnings: List[String]
):

  def durationMs: Long = finishedAt.toEpochMilli - startedAt.toEpochMilli

  def complete: Boolean = checks.forall(check => check.complete)

  def interfaceResult: Option[InterfaceResult] =
    checks.collectFirst { case result: InterfaceResult => result }

  def gatewayPings: List[PingResult] = pingsOfType(CheckType.GatewayPing)

  def externalPings: List[PingResult] = pingsOfType(CheckType.ExternalPing)

  def dnsResults: List[DnsResult] =
    checks.collect { case result: DnsResult => result }

  def httpResults: List[HttpResult] =
    checks.collect { case result: HttpResult => result }

  def traceResult: Option[TraceResult] =
    checks.collectFirst { case result: TraceResult => result }

  def allWarnings: List[String] =
    val own = warnings
    val fromChecks = checks.flatMap(check => check.warnings)
    own ++ fromChecks

  def unavailableChecks: List[CheckResult] =
    checks.filter(check => check.status == CheckStatus.Unavailable)

  private def pingsOfType(kind: CheckType): List[PingResult] =
    val result = List.newBuilder[PingResult]
    for check <- checks do
      check match
        case ping: PingResult if ping.checkType == kind => result += ping
        case _                                          => ()
    result.result()
