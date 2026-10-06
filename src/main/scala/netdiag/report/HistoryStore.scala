package netdiag.report

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.Instant
import netdiag.log.Logger
import netdiag.model.*
import scala.collection.mutable.ArrayBuffer
import ujson.{Arr, Bool, Num, Obj, Str, Value}

class HistoryException(message: String) extends RuntimeException(message)

//история запусков диагностики
class HistoryStore(file: Path, logger: Logger):

  def load(): List[DiagnosticSession] =
    if !Files.exists(file) then
      logger.info(s"Файл истории ещё не создан: $file")
      List.empty
    else
      val sessions = HistoryStore.fromJson(readFile())
      logger.info(s"Прочитано запусков из истории: ${sessions.size}")
      sessions

  def nextId(): Int =
    val numbers = load().map(session => session.id)
    if numbers.isEmpty then 1 else numbers.max + 1

  def append(session: DiagnosticSession): Unit =
    val kept = keepLast(load() :+ session)
    writeFile(kept)
    logger.info(s"Запуск №${session.id} сохранён в историю: $file")

  def find(id: Int): Option[DiagnosticSession] =
    val result = List.newBuilder[DiagnosticSession]
    for session <- load() do
      if session.id == id then result += session
    result.result().headOption

  def last(count: Int): List[DiagnosticSession] =
    val sessions = load()
    if sessions.size <= count then sessions
    else sessions.drop(sessions.size - count)

  def ids: List[Int] = load().map(session => session.id)

  private def keepLast(sessions: List[DiagnosticSession]): List[DiagnosticSession] =
    if sessions.size <= HistoryStore.maxSessions then sessions
    else sessions.drop(sessions.size - HistoryStore.maxSessions)

  private def readFile(): String =
    try String(Files.readAllBytes(file), StandardCharsets.UTF_8)
    catch case _: Exception => throw HistoryException(s"не удалось прочитать историю: $file")

  private def writeFile(sessions: List[DiagnosticSession]): Unit =
    try
      val parent = file.getParent
      if parent != null then Files.createDirectories(parent)
      val text = HistoryStore.toJson(sessions).render(indent = 2)
      Files.write(file, text.getBytes(StandardCharsets.UTF_8))
    catch
      case _: Exception =>
        throw HistoryException(s"не удалось сохранить историю: $file")

//преобразование запусков в json
object HistoryStore:

  val maxSessions = 50

  private val version = 1

  def toJson(sessions: List[DiagnosticSession]): Obj =
    val items = ArrayBuffer[Value]()
    for session <- sessions do items += sessionToJson(session)
    Obj.from(List(
      ("version", Num(version)),
      ("sessions", Arr(items))
    ))

  def fromJson(text: String): List[DiagnosticSession] =
    val root =
      try
        val value = ujson.read(text)
        if value.isInstanceOf[Obj] then value.asInstanceOf[Obj]
        else Obj()
      catch case _: Exception => throw HistoryException("история повреждена: некорректный JSON")

    val sessions = List.newBuilder[DiagnosticSession]
    root.value.get("sessions") match
      case Some(item) if item.isInstanceOf[Arr] =>
        for element <- item.asInstanceOf[Arr].value.toList do
          readSession(element) match
            case Some(session) => sessions += session
            case None           => ()
      case _ => ()
    sessions.result()


  private def sessionToJson(session: DiagnosticSession): Obj =
    val checks = ArrayBuffer[Value]()
    for check <- session.checks do checks += checkToJson(check)

    Obj.from(List(
      ("id", Num(session.id)),
      ("startedAt", Str(session.startedAt.toString)),
      ("finishedAt", Str(session.finishedAt.toString)),
      ("profileName", Str(session.profileName)),
      ("os", Str(session.os)),
      ("conclusion", conclusionToJson(session.conclusion)),
      ("warnings", stringArray(session.warnings)),
      ("checks", Arr(checks))
    ))

  private def readSession(value: Value): Option[DiagnosticSession] =
    val objectValue = asObj(value) match
      case Some(item) => item
      case None        => return None

    val checks = List.newBuilder[CheckResult]
    objectValue.value.get("checks") match
      case Some(item) if item.isInstanceOf[Arr] =>
        for element <- item.asInstanceOf[Arr].value.toList do
          readCheck(element) match
            case Some(check) => checks += check
            case None        => ()
      case _ => ()

    for
      id <- readInt(objectValue, "id")
      startedAt <- readInstant(objectValue, "startedAt")
      finishedAt <- readInstant(objectValue, "finishedAt")
    yield
      DiagnosticSession(
        id = id,
        startedAt = startedAt,
        finishedAt = finishedAt,
        profileName = readString(objectValue, "profileName"),
        os = readString(objectValue, "os"),
        checks = checks.result(),
        conclusion = readConclusion(objectValue),
        warnings = readStringList(objectValue, "warnings")
      )

  private def conclusionToJson(conclusion: Conclusion): Obj =
    Obj.from(List(
      ("kind", Str(conclusion.kind.label)),
      ("title", Str(conclusion.title)),
      ("details", stringArray(conclusion.details)),
      ("recommendations", stringArray(conclusion.recommendations))
    ))

  private def readConclusion(value: Obj): Conclusion =
    val conclusionValue = value.value.get("conclusion") match
      case Some(item) => asObj(item).getOrElse(Obj())
      case None        => Obj()
    val kind = ConclusionKind.values.find(item => item.label == readString(conclusionValue, "kind"))
    Conclusion(
      kind = kind.getOrElse(ConclusionKind.Unknown),
      title = readString(conclusionValue, "title"),
      details = readStringList(conclusionValue, "details"),
      recommendations = readStringList(conclusionValue, "recommendations")
    )

  //результаты проверок
  private def checkToJson(check: CheckResult): Obj =
    val common = List[(String, Value)](
      ("tool", Str(check.tool)),
      ("startedAt", Str(check.startedAt.toString)),
      ("finishedAt", Str(check.finishedAt.toString)),
      ("exitCode", Num(check.exitCode)),
      ("status", Str(check.status.label)),
      ("warnings", stringArray(check.warnings)),
      ("complete", Bool(check.complete)),
      ("rawOutput", Str(check.rawOutput))
    )

    val specific: List[(String, Value)] = check match
      case result: InterfaceResult => interfaceJson(result)
      case result: PingResult      => pingJson(result)
      case result: DnsResult       => dnsJson(result)
      case result: HttpResult      => httpJson(result)
      case result: TraceResult     => traceJson(result)

    Obj.from(("type", Str(check.checkType.label)) :: common ::: specific)

  private def readCheck(value: Value): Option[CheckResult] =
    asObj(value) match
      case None => None
      case Some(objectValue) =>
        val checkType = readString(objectValue, "type")
        try
          checkType match
            case "interface" => Some(readInterface(objectValue))
            case "gateway"   => Some(readPing(objectValue, CheckType.GatewayPing))
            case "external"  => Some(readPing(objectValue, CheckType.ExternalPing))
            case "dns"       => Some(readDns(objectValue))
            case "http"      => Some(readHttp(objectValue))
            case "trace"     => Some(readTrace(objectValue))
            case _           => None
        catch case _: Exception => None

  private def interfaceJson(result: InterfaceResult): List[(String, Value)] =
    val items = ArrayBuffer[Value]()
    for info <- result.interfaces do
      items += Obj.from(List(
        ("name", Str(info.name)),
        ("description", Str(info.description)),
        ("active", Bool(info.active)),
        ("ipv4Addresses", stringArray(info.ipv4Addresses)),
        ("gateway", optionalString(info.gateway)),
        ("dnsServers", stringArray(info.dnsServers))
      ))
    List(
      ("interfaces", Arr(items)),
      ("gateway", optionalString(result.gateway)),
      ("defaultRoutePresent", Bool(result.defaultRoutePresent))
    )

  private def readInterface(value: Obj): InterfaceResult =
    val items = List.newBuilder[InterfaceInfo]
    value.value.get("interfaces") match
      case Some(item) if item.isInstanceOf[Arr] =>
        for element <- item.asInstanceOf[Arr].value.toList do
          asObj(element) match
            case Some(infoValue) =>
              items += InterfaceInfo(
                name = readString(infoValue, "name"),
                description = readString(infoValue, "description"),
                active = readBool(infoValue, "active"),
                ipv4Addresses = readStringList(infoValue, "ipv4Addresses"),
                gateway = readOptionalString(infoValue, "gateway"),
                dnsServers = readStringList(infoValue, "dnsServers")
              )
            case None => ()
      case _ => ()

    InterfaceResult(
      tool = readString(value, "tool"),
      startedAt = readInstant(value, "startedAt").getOrElse(Instant.now()),
      finishedAt = readInstant(value, "finishedAt").getOrElse(Instant.now()),
      exitCode = readInt(value, "exitCode").getOrElse(-1),
      status = readStatus(value, "status"),
      interfaces = items.result(),
      gateway = readOptionalString(value, "gateway"),
      defaultRoutePresent = readBool(value, "defaultRoutePresent"),
      warnings = readStringList(value, "warnings"),
      complete = readBool(value, "complete"),
      rawOutput = readString(value, "rawOutput")
    )

  private def pingJson(result: PingResult): List[(String, Value)] =
    List(
      ("kind", Str(result.kind.label)),
      ("target", Str(result.target)),
      ("sent", Num(result.sent)),
      ("received", Num(result.received)),
      ("lossPercent", Num(result.lossPercent)),
      ("minMs", optionalNumber(result.minMs)),
      ("avgMs", optionalNumber(result.avgMs)),
      ("maxMs", optionalNumber(result.maxMs)),
      ("timeoutsInRow", Num(result.timeoutsInRow)),
      ("jitterMs", optionalNumber(result.jitterMs))
    )

  private def readPing(value: Obj, kind: CheckType): PingResult =
    PingResult(
      kind = kind,
      target = readString(value, "target"),
      tool = readString(value, "tool"),
      startedAt = readInstant(value, "startedAt").getOrElse(Instant.now()),
      finishedAt = readInstant(value, "finishedAt").getOrElse(Instant.now()),
      exitCode = readInt(value, "exitCode").getOrElse(-1),
      status = readStatus(value, "status"),
      sent = readInt(value, "sent").getOrElse(0),
      received = readInt(value, "received").getOrElse(0),
      lossPercent = readDouble(value, "lossPercent").getOrElse(0.0),
      minMs = readOptionalNumber(value, "minMs"),
      avgMs = readOptionalNumber(value, "avgMs"),
      maxMs = readOptionalNumber(value, "maxMs"),
      timeoutsInRow = readInt(value, "timeoutsInRow").getOrElse(0),
      jitterMs = readOptionalNumber(value, "jitterMs"),
      warnings = readStringList(value, "warnings"),
      complete = readBool(value, "complete"),
      rawOutput = readString(value, "rawOutput")
    )

  private def dnsJson(result: DnsResult): List[(String, Value)] =
    List(
      ("target", Str(result.target)),
      ("resolved", Bool(result.resolved)),
      ("addresses", stringArray(result.addresses)),
      ("server", optionalString(result.server)),
      ("timedOut", Bool(result.timedOut)),
      ("repeatedMatches", optionalBool(result.repeatedMatches))
    )

  private def readDns(value: Obj): DnsResult =
    DnsResult(
      target = readString(value, "target"),
      tool = readString(value, "tool"),
      startedAt = readInstant(value, "startedAt").getOrElse(Instant.now()),
      finishedAt = readInstant(value, "finishedAt").getOrElse(Instant.now()),
      exitCode = readInt(value, "exitCode").getOrElse(-1),
      status = readStatus(value, "status"),
      resolved = readBool(value, "resolved"),
      addresses = readStringList(value, "addresses"),
      server = readOptionalString(value, "server"),
      timedOut = readBool(value, "timedOut"),
      repeatedMatches = readOptionalBool(value, "repeatedMatches"),
      warnings = readStringList(value, "warnings"),
      complete = readBool(value, "complete"),
      rawOutput = readString(value, "rawOutput")
    )

  private def httpJson(result: HttpResult): List[(String, Value)] =
    List(
      ("target", Str(result.target)),
      ("connected", Bool(result.connected)),
      ("gotResponse", Bool(result.gotResponse)),
      ("code", optionalInt(result.code)),
      ("finalUrl", optionalString(result.finalUrl)),
      ("redirects", Num(result.redirects)),
      ("elapsedMs", Num(result.elapsedMs.toDouble)),
      ("tlsError", Bool(result.tlsError)),
      ("timedOut", Bool(result.timedOut)),
      ("errorMessage", optionalString(result.errorMessage))
    )

  private def readHttp(value: Obj): HttpResult =
    HttpResult(
      target = readString(value, "target"),
      tool = readString(value, "tool"),
      startedAt = readInstant(value, "startedAt").getOrElse(Instant.now()),
      finishedAt = readInstant(value, "finishedAt").getOrElse(Instant.now()),
      exitCode = readInt(value, "exitCode").getOrElse(-1),
      status = readStatus(value, "status"),
      connected = readBool(value, "connected"),
      gotResponse = readBool(value, "gotResponse"),
      code = readOptionalInt(value, "code"),
      finalUrl = readOptionalString(value, "finalUrl"),
      redirects = readInt(value, "redirects").getOrElse(0),
      elapsedMs = readOptionalNumber(value, "elapsedMs").getOrElse(0L),
      tlsError = readBool(value, "tlsError"),
      timedOut = readBool(value, "timedOut"),
      errorMessage = readOptionalString(value, "errorMessage"),
      warnings = readStringList(value, "warnings"),
      complete = readBool(value, "complete"),
      rawOutput = readString(value, "rawOutput")
    )

  private def traceJson(result: TraceResult): List[(String, Value)] =
    val items = ArrayBuffer[Value]()
    for hop <- result.hops do
      items += Obj.from(List(
        ("index", Num(hop.index)),
        ("address", optionalString(hop.address)),
        ("timesMs", longArray(hop.timesMs))
      ))
    List(
      ("target", Str(result.target)),
      ("hops", Arr(items)),
      ("reachedTarget", Bool(result.reachedTarget))
    )

  private def readTrace(value: Obj): TraceResult =
    val hops = List.newBuilder[TraceHop]
    value.value.get("hops") match
      case Some(item) if item.isInstanceOf[Arr] =>
        for element <- item.asInstanceOf[Arr].value.toList do
          asObj(element) match
            case Some(hopValue) =>
              hops += TraceHop(
                index = readInt(hopValue, "index").getOrElse(0),
                address = readOptionalString(hopValue, "address"),
                timesMs = readLongList(hopValue, "timesMs")
              )
            case None => ()
      case _ => ()

    TraceResult(
      target = readString(value, "target"),
      tool = readString(value, "tool"),
      startedAt = readInstant(value, "startedAt").getOrElse(Instant.now()),
      finishedAt = readInstant(value, "finishedAt").getOrElse(Instant.now()),
      exitCode = readInt(value, "exitCode").getOrElse(-1),
      status = readStatus(value, "status"),
      hops = hops.result(),
      reachedTarget = readBool(value, "reachedTarget"),
      warnings = readStringList(value, "warnings"),
      complete = readBool(value, "complete"),
      rawOutput = readString(value, "rawOutput")
    )

  //простые значения

  private def stringArray(values: List[String]): Value =
    val items = ArrayBuffer[Value]()
    for value <- values do items += Str(value)
    Arr(items)

  private def longArray(values: List[Long]): Value =
    val items = ArrayBuffer[Value]()
    for value <- values do items += Num(value.toDouble)
    Arr(items)

  private def optionalString(value: Option[String]): Value =
    value match
      case Some(text) => Str(text)
      case None       => ujson.Null

  private def optionalNumber(value: Option[Long]): Value =
    value match
      case Some(number) => Num(number.toDouble)
      case None         => ujson.Null

  private def optionalInt(value: Option[Int]): Value =
    value match
      case Some(number) => Num(number.toDouble)
      case None         => ujson.Null

  private def optionalBool(value: Option[Boolean]): Value =
    value match
      case Some(flag) => Bool(flag)
      case None       => ujson.Null

  private def asObj(value: Value): Option[Obj] =
    if value.isInstanceOf[Obj] then Some(value.asInstanceOf[Obj]) else None

  private def readString(value: Obj, field: String): String =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Str] => item.str
      case _                                     => ""

  private def readOptionalString(value: Obj, field: String): Option[String] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Str] => Some(item.str)
      case _                                     => None

  private def readInt(value: Obj, field: String): Option[Int] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Num] => Some(item.num.toInt)
      case _                                    => None

  private def readOptionalInt(value: Obj, field: String): Option[Int] =
    readInt(value, field)

  private def readDouble(value: Obj, field: String): Option[Double] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Num] => Some(item.num)
      case _                                    => None

  private def readOptionalNumber(value: Obj, field: String): Option[Long] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Num] => Some(item.num.toLong)
      case _                                    => None

  private def readBool(value: Obj, field: String): Boolean =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Bool] => item.bool
      case _                                      => false

  private def readOptionalBool(value: Obj, field: String): Option[Boolean] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Bool] => Some(item.bool)
      case _                                      => None

  private def readStatus(value: Obj, field: String): CheckStatus =
    val text = readString(value, field)
    CheckStatus.values.find(item => item.label == text).getOrElse(CheckStatus.Unavailable)

  private def readInstant(value: Obj, field: String): Option[Instant] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Str] =>
        try Some(Instant.parse(item.str))
        catch case _: Exception => None
      case _ => None

  private def readStringList(value: Obj, field: String): List[String] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Arr] =>
        val result = List.newBuilder[String]
        for element <- item.asInstanceOf[Arr].value.toList do
          if element.isInstanceOf[Str] then result += element.str
        result.result()
      case _ => List.empty

  private def readLongList(value: Obj, field: String): List[Long] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Arr] =>
        val result = List.newBuilder[Long]
        for element <- item.asInstanceOf[Arr].value.toList do
          if element.isInstanceOf[Num] then result += element.num.toLong
        result.result()
      case _ => List.empty
