package netdiag.config

import netdiag.effect.IO

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import ujson.{Arr, Num, Obj, Str, Value}
import netdiag.error.ConfigError

object ConfigLoader:
  def load(path: Path): IO[Either[ConfigError, AppConfig]] = IO.delay(loadNow(path))
  def reload(path: Path): IO[Either[ConfigError, AppConfig]] = IO.delay(reloadNow(path))
  def save(path: Path, config: AppConfig): IO[Either[ConfigError, Unit]] = IO.delay(saveNow(path, config))


  private val DefaultThresholds = Thresholds(
    warningLatencyMilliseconds = 100,
    criticalLatencyMilliseconds = 300,
    warningPacketLossPercent = 5.0,
    criticalPacketLossPercent = 20.0,
    warningHttpTimeMilliseconds = 2000
  )

  private def loadNow(path: Path): Either[ConfigError, AppConfig] =
    if Files.exists(path) then
      readFile(path).flatMap(parse)
    else
      for
        text <- readDefaultTemplate()
        config <- parse(text)
        _ <- saveNow(path, config)
      yield config

  private def reloadNow(path: Path): Either[ConfigError, AppConfig] =
    if !Files.exists(path) then Left(ConfigError.FileMissing(path))
    else readFile(path).flatMap(parse)

  private def saveNow(path: Path, config: AppConfig): Either[ConfigError, Unit] =
    try
      val parent = path.getParent
      if parent != null then Files.createDirectories(parent)
      val text = toJson(config).render(indent = 2)
      Files.write(path, text.getBytes(StandardCharsets.UTF_8))
      Right(())
    catch
      case _: Exception => Left(ConfigError.WriteFailed(path))

  def parse(text: String): Either[ConfigError, AppConfig] =
    readJson(text).flatMap { root =>
      asObj(root, "корень конфигурации").flatMap { objectValue =>
        readProfiles(objectValue).map { profiles =>
          AppConfig(
            logFile = readString(objectValue, "logFile", "network-diagnostic.log"),
            historyFile = readString(objectValue, "historyFile", "diagnostic-history.json"),
            reportDirectory = readString(objectValue, "reportDirectory", "reports"),
            defaultProfile = readString(objectValue, "defaultProfile", "home"),
            profiles = profiles
          )
        }
      }
    }

  def toJson(config: AppConfig): Obj =
    val profilesValue = Obj()
    for name <- config.profileNames do
      profilesValue.value(name) = profileToJson(config.profiles(name))

    Obj.from(List(
      ("logFile", Str(config.logFile)),
      ("historyFile", Str(config.historyFile)),
      ("reportDirectory", Str(config.reportDirectory)),
      ("defaultProfile", Str(config.defaultProfile)),
      ("profiles", profilesValue)
    ))

  private def profileToJson(profile: Profile): Obj =
    val thresholds = profile.thresholds
    val thresholdsValue = Obj.from(List(
      ("warningLatencyMilliseconds", Num(thresholds.warningLatencyMilliseconds)),
      ("criticalLatencyMilliseconds", Num(thresholds.criticalLatencyMilliseconds)),
      ("warningPacketLossPercent", Num(thresholds.warningPacketLossPercent)),
      ("criticalPacketLossPercent", Num(thresholds.criticalPacketLossPercent)),
      ("warningHttpTimeMilliseconds", Num(thresholds.warningHttpTimeMilliseconds))
    ))

    Obj.from(List(
      ("description", Str(profile.description)),
      ("gateway", Str(gatewayText(profile.gateway))),
      ("externalIpTargets", stringArray(profile.externalIpTargets)),
      ("dnsNames", stringArray(profile.dnsNames)),
      ("httpTargets", stringArray(profile.httpTargets)),
      ("traceTarget", optionalString(profile.traceTarget)),
      ("pingCount", Num(profile.pingCount)),
      ("timeoutMilliseconds", Num(profile.timeoutMilliseconds)),
      ("maximumRouteHops", Num(profile.maximumRouteHops)),
      ("thresholds", thresholdsValue)
    ))

  private def gatewayText(gateway: Gateway): String =
    gateway match
      case Gateway.Auto           => "auto"
      case Gateway.Address(value) => value

  private def stringArray(values: List[String]): Value =
    val buffer = ArrayBuffer[Value]()
    for item <- values do
      buffer += Str(item)
    Arr(buffer)

  private def optionalString(value: Option[String]): Value =
    value match
      case Some(text) => Str(text)
      case None       => ujson.Null

  private def readJson(text: String): Either[ConfigError, Value] =
    try Right(ujson.read(text))
    catch case _: Exception => Left(ConfigError.ParseFailed)

  private def readProfiles(root: Obj): Either[ConfigError, Map[String, Profile]] =
    root.value.get("profiles") match
      case None => Right(Map.empty)
      case Some(value) =>
        asObj(value, "раздел profiles").flatMap { profilesValue =>
          val parsed = profilesValue.value.toList.map { (name, profileValue) =>
            asObj(profileValue, s"профиль '$name'")
              .flatMap(objectValue => readProfile(name, objectValue))
              .map(profile => (name, profile))
          }
          sequence(parsed).map(items => items.toMap)
        }

  private def readProfile(name: String, value: Obj): Either[ConfigError, Profile] =
    val thresholdsResult = value.value.get("thresholds") match
      case Some(item) => asObj(item, s"раздел thresholds профиля '$name'").map(readThresholds)
      case None       => Right(DefaultThresholds)

    thresholdsResult.map { thresholds =>
      Profile(
        name = name,
        description = readString(value, "description", ""),
        gateway = readGateway(value),
        externalIpTargets = readStringList(value, "externalIpTargets"),
        dnsNames = readStringList(value, "dnsNames"),
        httpTargets = readStringList(value, "httpTargets"),
        traceTarget = readOptionalString(value, "traceTarget"),
        pingCount = readInt(value, "pingCount", 4),
        timeoutMilliseconds = readInt(value, "timeoutMilliseconds", 2000),
        maximumRouteHops = readInt(value, "maximumRouteHops", 20),
        thresholds = thresholds
      )
    }

  private def readThresholds(value: Obj): Thresholds =
    Thresholds(
      warningLatencyMilliseconds = readInt(
        value, "warningLatencyMilliseconds", DefaultThresholds.warningLatencyMilliseconds),
      criticalLatencyMilliseconds = readInt(
        value, "criticalLatencyMilliseconds", DefaultThresholds.criticalLatencyMilliseconds),
      warningPacketLossPercent = readDouble(
        value, "warningPacketLossPercent", DefaultThresholds.warningPacketLossPercent),
      criticalPacketLossPercent = readDouble(
        value, "criticalPacketLossPercent", DefaultThresholds.criticalPacketLossPercent),
      warningHttpTimeMilliseconds = readInt(
        value, "warningHttpTimeMilliseconds", DefaultThresholds.warningHttpTimeMilliseconds)
    )

  private def readGateway(value: Obj): Gateway =
    val text = readString(value, "gateway", "auto").trim
    if text.toLowerCase == "auto" then Gateway.Auto else Gateway.Address(text)

  private def sequence[A](values: List[Either[ConfigError, A]]): Either[ConfigError, List[A]] =
    values match
      case Nil                  => Right(Nil)
      case Left(error) :: _     => Left(error)
      case Right(value) :: rest => sequence(rest).map(others => value :: others)

  private def asObj(value: Value, what: String): Either[ConfigError, Obj] =
    if value.isInstanceOf[Obj] then Right(value.asInstanceOf[Obj])
    else Left(ConfigError.NotAnObject(what))

  private def readString(value: Obj, field: String, default: String): String =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Str] => item.str
      case _                                    => default

  private def readOptionalString(value: Obj, field: String): Option[String] =
    readString(value, field, "").trim match
      case ""    => None
      case other => Some(other)

  private def readInt(value: Obj, field: String, default: Int): Int =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[ujson.Num] => item.num.toInt
      case _                                          => default

  private def readDouble(value: Obj, field: String, default: Double): Double =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[ujson.Num] => item.num
      case _                                          => default

  private def readStringList(value: Obj, field: String): List[String] =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Arr] =>
        item.asInstanceOf[Arr].value.toList.collect { case element if element.isInstanceOf[Str] => element.str }
      case _ => List.empty

  private def readFile(path: Path): Either[ConfigError, String] =
    try Right(String(Files.readAllBytes(path), StandardCharsets.UTF_8))
    catch case _: Exception => Left(ConfigError.ReadFailed(path))

  private def readDefaultTemplate(): Either[ConfigError, String] =
    val stream = getClass.getResourceAsStream("/default-config.json")
    if stream == null then Left(ConfigError.TemplateMissing)
    else
      try Right(String(stream.readAllBytes(), StandardCharsets.UTF_8))
      finally stream.close()
