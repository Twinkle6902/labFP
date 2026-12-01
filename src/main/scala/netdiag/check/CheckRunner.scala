package netdiag.check

import netdiag.effect.IO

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
    results.collect { case ping: PingResult if ping.checkType == kind => ping }

//выполнение проверки профиля
class CheckRunner(runner: CommandRunner, logger: Logger):

  private val interfaceCheck = new InterfaceCheck(runner, logger)
  private val pingCheck = new PingCheck(runner, logger)
  private val dnsCheck = new DnsCheck(runner, logger)
  private val httpCheck = new HttpCheck(runner, logger)
  private val traceCheck = new TraceCheck(runner, logger)


  def run(
      profile: Profile,
      tools: ToolReport,
      onCheck: CheckResult => IO[Unit] = _ => IO.unit
  ): IO[DiagnosticChecks] =
    def emit[A <: CheckResult](action: IO[A]): IO[A] =
      action.flatMap(result => onCheck(result).map(_ => result))

    for
      _ <- IO.delay(logger.info(s"Начата диагностика: profile=${profile.name}"))
      interfaceResult <- emit(interfaceCheck.run(profile, tools))
      gateway <- emit(interfaceResult.gateway match
        case Some(address) => pingCheck.run(CheckType.GatewayPing, address, profile, tools)
        case None => IO.delay(gatewaySkipped()))
      external <- IO.traverse(profile.externalIpTargets)(target => emit(pingCheck.run(CheckType.ExternalPing, target, profile, tools)))
      dns <- IO.traverse(profile.dnsNames)(name => emit(dnsCheck.run(name, tools)))
      http <- IO.traverse(profile.httpTargets)(url => emit(httpCheck.run(url, profile.thresholds.warningHttpTimeMilliseconds, tools)))
      trace <- profile.traceTarget match
        case Some(target) => emit(traceCheck.run(target, profile, tools)).map(result => List(result))
        case None => IO.delay {
          logger.warn("Узел для трассировки не задан, проверка пропущена")
          List.empty[TraceResult]
        }
      results = List(interfaceResult, gateway) ++ external ++ dns ++ http ++ trace
      _ <- IO.delay(logger.info(s"Диагностика завершена: выполнено проверок=${results.size}"))
    yield DiagnosticChecks(tools, results)

  //проверка шлюза, которую невозможно выполнить без адреса шлюза
  private def gatewaySkipped(): PingResult =
    logger.warn("Проверка шлюза недоступна: адрес шлюза не определён")
    val now = java.time.Instant.now()
    PingResult(
      kind = CheckType.GatewayPing,
      target = "шлюз",
      tool = "ping",
      startedAt = now,
      finishedAt = now,
      exitCode = None,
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
