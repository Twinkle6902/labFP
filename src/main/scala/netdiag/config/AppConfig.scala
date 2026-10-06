package netdiag.config

//модель конфигурации
case class Thresholds(
    warningLatencyMilliseconds: Int,
    criticalLatencyMilliseconds: Int,
    warningPacketLossPercent: Double,
    criticalPacketLossPercent: Double,
    warningHttpTimeMilliseconds: Int
)

case class Profile(
    name: String,
    description: String,
    gateway: String,
    externalIpTargets: List[String],
    dnsNames: List[String],
    httpTargets: List[String],
    traceTarget: String,
    pingCount: Int,
    timeoutMilliseconds: Int,
    maximumRouteHops: Int,
    thresholds: Thresholds
):

  def gatewayIsAuto: Boolean = gateway.trim.toLowerCase == "auto"

  def gatewayAddress: Option[String] =
    if gatewayIsAuto then None else Some(gateway.trim)

  def describe: List[String] =
    val gatewayText = if gatewayIsAuto then "auto (определяется автоматически)" else gateway
    val external = if externalIpTargets.isEmpty then "не заданы" else externalIpTargets.mkString(", ")
    val dns = if dnsNames.isEmpty then "не заданы" else dnsNames.mkString(", ")
    val http = if httpTargets.isEmpty then "не заданы" else httpTargets.mkString(", ")
    val trace = if traceTarget.trim.isEmpty then "не задан" else traceTarget
    List(
      s"Профиль: $name",
      s"  Описание: $description",
      s"  Шлюз: $gatewayText",
      s"  Внешние IP: $external",
      s"  Домены для DNS: $dns",
      s"  Веб-ресурсы: $http",
      s"  Трассировка до: $trace",
      s"  Пакетов для ping: $pingCount",
      s"  Таймаут, мс: $timeoutMilliseconds",
      s"  Максимум переходов: $maximumRouteHops",
      s"  Пороги: задержка ${thresholds.warningLatencyMilliseconds}/${thresholds.criticalLatencyMilliseconds} мс," +
        s" потери ${thresholds.warningPacketLossPercent}/${thresholds.criticalPacketLossPercent} %"
    )

case class AppConfig(
    logFile: String,
    historyFile: String,
    reportDirectory: String,
    defaultProfile: String,
    profiles: Map[String, Profile]
):

  def profileNames: List[String] = profiles.keys.toList.sorted

  def findProfile(name: String): Option[Profile] = profiles.get(name.trim)

  def hasProfile(name: String): Boolean = findProfile(name).isDefined

  def withProfile(profile: Profile): AppConfig =
    val newProfiles = profiles + (profile.name -> profile)
    copy(profiles = newProfiles)

  def withDefaultProfile(name: String): AppConfig = copy(defaultProfile = name)
