package netdiag.report

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import netdiag.analysis.ConclusionEngine
import netdiag.analysis.EngineFixtures.*
import netdiag.log.Logger
import netdiag.model.*

/** Тесты сохранения и чтения истории запусков. */
class HistoryStoreSuite extends munit.FunSuite:

  private val logger = Logger.disabled

  private def newStore(): (Path, HistoryStore) =
    val directory = Files.createTempDirectory("netdiag-history")
    val file = directory.resolve("history.json")
    (directory, new HistoryStore(file, logger))

  private def loadSessions(store: HistoryStore): List[DiagnosticSession] =
    store.load() match
      case Right(sessions) => sessions
      case Left(error)     => fail(s"не удалось прочитать историю: ${error.describe.mkString("; ")}")

  private def appendSession(store: HistoryStore, session: DiagnosticSession): Unit =
    store.append(session) match
      case Right(_)    => ()
      case Left(error) => fail(s"не удалось сохранить историю: ${error.describe.mkString("; ")}")

  private def nextId(store: HistoryStore): Int =
    store.nextId() match
      case Right(id)   => id
      case Left(error) => fail(s"не удалось получить номер запуска: ${error.describe.mkString("; ")}")

  private def findSession(store: HistoryStore, id: Int): Option[DiagnosticSession] =
    store.find(id) match
      case Right(value) => value
      case Left(error)  => fail(s"не удалось найти запуск: ${error.describe.mkString("; ")}")

  private def lastSessions(store: HistoryStore, count: Int): List[DiagnosticSession] =
    store.last(count) match
      case Right(sessions) => sessions
      case Left(error)     => fail(s"не удалось получить запуски: ${error.describe.mkString("; ")}")

  private def idsList(store: HistoryStore): List[Int] =
    store.ids() match
      case Right(values) => values
      case Left(error)   => fail(s"не удалось получить номера запусков: ${error.describe.mkString("; ")}")

  /** Запуск со всеми видами проверок. */
  private def sampleSession(id: Int): DiagnosticSession =
    val checks = buildChecks(
      interfaces(true, true, CheckStatus.Success),
      ping(CheckType.GatewayPing, "192.168.3.1", 4),
      ping(CheckType.ExternalPing, "1.1.1.1", 3, lossPercent = 25.0, avgMs = Some(96L), status = CheckStatus.Warning),
      dns("example.com", true, Some(false)),
      http("https://example.com", true, Some(200)),
      trace(true, 3, CheckStatus.Success)
    )
    session(id, checks, ConclusionEngine.build(checks, thresholds))

  test("пустая история: файл ещё не создан") {
    val (_, store) = newStore()
    assertEquals(loadSessions(store), Nil)
    assertEquals(nextId(store), 1)
    assertEquals(idsList(store), Nil)
  }

  test("запуск сохраняется и читается обратно без потерь") {
    val (_, store) = newStore()
    appendSession(store, sampleSession(1))
    val loaded = loadSessions(store)
    assertEquals(loaded.size, 1)
    val original = sampleSession(1)
    val copy = loaded.head
    assertEquals(copy.id, original.id)
    assertEquals(copy.startedAt, original.startedAt)
    assertEquals(copy.finishedAt, original.finishedAt)
    assertEquals(copy.profileName, original.profileName)
    assertEquals(copy.os, original.os)
    assertEquals(copy.warnings, original.warnings)
    assertEquals(copy.conclusion.kind, original.conclusion.kind)
    assertEquals(copy.conclusion.title, original.conclusion.title)
    assertEquals(copy.conclusion.details, original.conclusion.details)
    assertEquals(copy.conclusion.recommendations, original.conclusion.recommendations)
    assertEquals(copy.checks.size, original.checks.size)
    assertEquals(copy.checks.map(_.checkType), original.checks.map(_.checkType))
    assertEquals(copy.checks.map(_.status), original.checks.map(_.status))
  }

  test("сохраняются все поля результатов проверок") {
    val (_, store) = newStore()
    appendSession(store, sampleSession(1))
    val checks = loadSessions(store).head.checks

    val interfaceResult = checks.collectFirst { case result: InterfaceResult => result }.get
    assertEquals(interfaceResult.interfaces.size, 1)
    assertEquals(interfaceResult.interfaces.head.name, "Ethernet")
    assertEquals(interfaceResult.interfaces.head.ipv4Addresses, List("192.168.3.2"))
    assertEquals(interfaceResult.interfaces.head.active, true)
    assertEquals(interfaceResult.gateway, Some("192.168.3.1"))
    assertEquals(interfaceResult.defaultRoutePresent, true)

    val external = checks.collect { case result: PingResult if result.checkType == CheckType.ExternalPing => result }.head
    assertEquals(external.target, "1.1.1.1")
    assertEquals(external.sent, 4)
    assertEquals(external.received, 3)
    assertEquals(external.lossPercent, 25.0)
    assertEquals(external.avgMs, Some(96L))
    assertEquals(external.maxMs, Some(96L))
    assertEquals(external.timeoutsInRow, 0)
    assertEquals(external.jitterMs, None)

    val gateway = checks.collect { case result: PingResult if result.checkType == CheckType.GatewayPing => result }.head
    assertEquals(gateway.checkType, CheckType.GatewayPing)

    val dnsResult = checks.collectFirst { case result: DnsResult => result }.get
    assertEquals(dnsResult.target, "example.com")
    assertEquals(dnsResult.resolved, true)
    assertEquals(dnsResult.addresses, List("93.184.216.34"))
    assertEquals(dnsResult.repeatedMatches, Some(false))

    val httpResult = checks.collectFirst { case result: HttpResult => result }.get
    assertEquals(httpResult.code, Some(200))
    assertEquals(httpResult.gotResponse, true)
    assertEquals(httpResult.elapsedMs, 200L)

    val traceResult = checks.collectFirst { case result: TraceResult => result }.get
    assertEquals(traceResult.hops.size, 3)
    assertEquals(traceResult.hops.head.index, 1)
    assertEquals(traceResult.hops.head.address, Some("10.0.0.1"))
    assertEquals(traceResult.hops.head.timesMs, List(10L, 12L, 11L))
    assertEquals(traceResult.reachedTarget, true)
  }

  test("необработанный вывод утилит сохраняется") {
    val (directory, store) = newStore()
    val base = sampleSession(1)
    val withRaw = base.copy(checks =
      base.checks.map(check =>
        check match
          case ping: PingResult => ping.copy(rawOutput = "Статистика Ping для 1.1.1.1: вывод")
          case other            => other
      )
    )
    appendSession(store, withRaw)
    val ping = loadSessions(store).head.checks.collectFirst { case result: PingResult => result }.get
    assertEquals(ping.rawOutput, "Статистика Ping для 1.1.1.1: вывод")
    Files.deleteIfExists(directory.resolve("history.json"))
    Files.deleteIfExists(directory)
  }

  test("номера запусков продолжаются") {
    val (_, store) = newStore()
    appendSession(store, sampleSession(1))
    appendSession(store, sampleSession(2))
    assertEquals(idsList(store), List(1, 2))
    assertEquals(nextId(store), 3)
  }

  test("запуск находится по номеру") {
    val (_, store) = newStore()
    appendSession(store, sampleSession(1))
    appendSession(store, sampleSession(2))
    assertEquals(findSession(store, 2).map(_.id), Some(2))
    assertEquals(findSession(store, 7), None)
  }

  test("последние запуски выбираются в обратном порядке") {
    val (_, store) = newStore()
    for id <- 1 to 5 do appendSession(store, sampleSession(id))
    assertEquals(lastSessions(store, 2).map(_.id), List(4, 5))
  }

  test("история ограничена по размеру файла") {
    val (_, store) = newStore()
    for id <- 1 to HistoryStore.maxSessions + 10 do appendSession(store, sampleSession(id))
    val ids = idsList(store)
    assertEquals(ids.size, HistoryStore.maxSessions)
    assertEquals(ids.last, HistoryStore.maxSessions + 10)
  }

  test("повреждённый файл не приводит к аварии: чтение возвращает ошибку") {
    val (directory, store) = newStore()
    Files.write(directory.resolve("history.json"), "{ это не json".getBytes(StandardCharsets.UTF_8))
    assert(store.load().isLeft)
    Files.deleteIfExists(directory.resolve("history.json"))
    Files.deleteIfExists(directory)
  }

  test("часть записей повреждена: остальные читаются") {
    val text =
      """
        |{
        |  "version": 1,
        |  "sessions": [
        |    { "не запуск": true },
        |    {
        |      "id": 7,
        |      "startedAt": "2026-01-02T03:04:05Z",
        |      "finishedAt": "2026-01-02T03:05:05Z",
        |      "profileName": "home",
        |      "os": "Windows 11",
        |      "conclusion": { "kind": "healthy", "title": "всё хорошо", "details": [], "recommendations": [] },
        |      "warnings": [],
        |      "checks": [ { "type": "dns", "tool": "nslookup", "status": "failed", "target": "example.com" } ]
        |    }
        |  ]
        |}
        |""".stripMargin
    val sessions = HistoryStore.fromJson(text) match
      case Right(value) => value
      case Left(error)  => fail(s"не удалось разобрать историю: ${error.describe.mkString("; ")}")
    assertEquals(sessions.size, 1)
    assertEquals(sessions.head.id, 7)
    assertEquals(sessions.head.profileName, "home")
    assertEquals(sessions.head.checks.size, 1)
    assertEquals(sessions.head.checks.head.status, CheckStatus.Failed)
  }
