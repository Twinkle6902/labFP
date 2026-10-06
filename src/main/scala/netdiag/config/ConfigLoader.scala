package netdiag.config

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import ujson.{Arr, Num, Obj, Str, Value}

class ConfigException(message: String) extends RuntimeException(message)

object ConfigLoader:

  private val DefaultThresholds = Thresholds(
    warningLatencyMilliseconds = 100,
    criticalLatencyMilliseconds = 300,
    warningPacketLossPercent = 5.0,
    criticalPacketLossPercent = 20.0,
    warningHttpTimeMilliseconds = 2000
  )

  def load(path: Path): AppConfig =
    if Files.exists(path) then
      parse(readFile(path))
    else
      val config = parse(readDefaultTemplate())
      save(path, config)
      config

  def reload(path: Path): AppConfig =
    if !Files.exists(path) then
      throw ConfigException(s"файл конфигурации не найден: $path")
    parse(readFile(path))

  def save(path: Path, config: AppConfig): Unit =
    try
      val parent = path.getParent
      if parent != null then Files.createDirectories(parent)
      val text = toJson(config).render(indent = 2)
      Files.write(path, text.getBytes(StandardCharsets.UTF_8))
    catch
      case _: Exception =>
        throw ConfigException("не удалось сохранить конфигурацию")

  def parse(text: String): AppConfig =
    val root =
      try
        ujson.read(text)
      catch
        case _: Exception =>
          throw ConfigException("не удалось разобрать конфигурацию: некорректный JSON")

    val objectValue = asObj(root, "корень конфигурации")

    AppConfig(
      logFile = readString(objectValue, "logFile", "network-diagnostic.log"),
      historyFile = readString(objectValue, "historyFile", "diagnostic-history.json"),
      reportDirectory = readString(objectValue, "reportDirectory", "reports"),
      defaultProfile = readString(objectValue, "defaultProfile", "home"),
      profiles = readProfiles(objectValue)
    )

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
      ("gateway", Str(profile.gateway)),
      ("externalIpTargets", stringArray(profile.externalIpTargets)),
      ("dnsNames", stringArray(profile.dnsNames)),
      ("httpTargets", stringArray(profile.httpTargets)),
      ("traceTarget", Str(profile.traceTarget)),
      ("pingCount", Num(profile.pingCount)),
      ("timeoutMilliseconds", Num(profile.timeoutMilliseconds)),
      ("maximumRouteHops", Num(profile.maximumRouteHops)),
      ("thresholds", thresholdsValue)
    ))

  private def stringArray(values: List[String]): Value =
    val buffer = ArrayBuffer[Value]()
    for item <- values do
      buffer += Str(item)
    Arr(buffer)

  private def readProfiles(root: Obj): Map[String, Profile] =
    val result = Map.newBuilder[String, Profile]
    root.value.get("profiles") match
      case None => ()
      case Some(value) =>
        val profilesValue = asObj(value, "раздел profiles")
        for (name, profileValue) <- profilesValue.value do
          val profileObject = asObj(profileValue, s"профиль '$name'")
          result += (name -> readProfile(name, profileObject))
    result.result()

  private def readProfile(name: String, value: Obj): Profile =
    val thresholdsValue = value.value.get("thresholds") match
      case Some(item) => asObj(item, s"раздел thresholds профиля '$name'")
      case None        => Obj()

    val thresholds = Thresholds(
      warningLatencyMilliseconds = readInt(
        thresholdsValue, "warningLatencyMilliseconds", DefaultThresholds.warningLatencyMilliseconds),
      criticalLatencyMilliseconds = readInt(
        thresholdsValue, "criticalLatencyMilliseconds", DefaultThresholds.criticalLatencyMilliseconds),
      warningPacketLossPercent = readDouble(
        thresholdsValue, "warningPacketLossPercent", DefaultThresholds.warningPacketLossPercent),
      criticalPacketLossPercent = readDouble(
        thresholdsValue, "criticalPacketLossPercent", DefaultThresholds.criticalPacketLossPercent),
      warningHttpTimeMilliseconds = readInt(
        thresholdsValue, "warningHttpTimeMilliseconds", DefaultThresholds.warningHttpTimeMilliseconds)
    )

    Profile(
      name = name,
      description = readString(value, "description", ""),
      gateway = readString(value, "gateway", "auto"),
      externalIpTargets = readStringList(value, "externalIpTargets"),
      dnsNames = readStringList(value, "dnsNames"),
      httpTargets = readStringList(value, "httpTargets"),
      traceTarget = readString(value, "traceTarget", ""),
      pingCount = readInt(value, "pingCount", 4),
      timeoutMilliseconds = readInt(value, "timeoutMilliseconds", 2000),
      maximumRouteHops = readInt(value, "maximumRouteHops", 20),
      thresholds = thresholds
    )

  private def asObj(value: Value, what: String): Obj =
    if value.isInstanceOf[Obj] then value.asInstanceOf[Obj]
    else throw ConfigException(s"$what должен быть объектом JSON")

  private def readString(value: Obj, field: String, default: String): String =
    value.value.get(field) match
      case Some(item) if item.isInstanceOf[Str] => item.str
      case _                                    => default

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
        val result = List.newBuilder[String]
        for element <- item.asInstanceOf[Arr].value.toList do
          if element.isInstanceOf[Str] then result += element.str
        result.result()
      case _ => List.empty

  private def readFile(path: Path): String =
    try
      String(Files.readAllBytes(path), StandardCharsets.UTF_8)
    catch
      case _: Exception =>
        throw ConfigException("не удалось прочитать файл конфигурации")

  private def readDefaultTemplate(): String =
    val stream = getClass.getResourceAsStream("/default-config.json")
    if stream == null then
      throw ConfigException("не найден встроенный шаблон конфигурации default-config.json")
    try
      String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally
      stream.close()
