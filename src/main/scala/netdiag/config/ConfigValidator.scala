package netdiag.config

object Format:

  def isIpv4(address: String): Boolean =
    val parts = address.trim.split("\\.", -1)
    if parts.length != 4 then return false
    var valid = true
    for part <- parts do
      if part.isEmpty then valid = false
      else if part.exists(character => character < '0' || character > '9') then valid = false
      else
        val number = part.toInt
        if number < 0 || number > 255 then valid = false
    valid

  def isIpv6(address: String): Boolean =
    val text = address.trim
    if text.isEmpty then false
    else if !text.contains(":") then false
    else
      val allowed = "0123456789abcdefABCDEF:."
      text.forall(character => allowed.contains(character))

  def isIpAddress(address: String): Boolean =
    isIpv4(address) || isIpv6(address)

  def isHttpUrl(url: String): Boolean =
    val text = url.trim
    if !text.startsWith("http://") && !text.startsWith("https://") then return false
    val withoutScheme =
      if text.startsWith("https://") then text.substring(8) else text.substring(7)
    val host = withoutScheme.takeWhile(character => character != '/' && character != '?')
    val cleanHost = if host.startsWith("[") then host else host.takeWhile(character => character != ':')
    cleanHost.contains('.') || cleanHost.contains(':')

case class ValidationResult(errors: List[String], warnings: List[String]):
  def isValid: Boolean = errors.isEmpty
  def hasWarnings: Boolean = warnings.nonEmpty

  def describe: List[String] =
    val errorLines = errors.map(message => s"  ошибка: $message")
    val warningLines = warnings.map(message => s"  предупреждение: $message")
    errorLines ++ warningLines

object ConfigValidator:

  def validate(config: AppConfig): ValidationResult =
    val errors = List.newBuilder[String]
    val warnings = List.newBuilder[String]

    if config.logFile.trim.isEmpty then errors += "не указан путь к файлу журнала (logFile)"
    if config.historyFile.trim.isEmpty then errors += "не указан путь к файлу истории (historyFile)"
    if config.reportDirectory.trim.isEmpty then errors += "не указан каталог для отчётов (reportDirectory)"

    if config.profiles.isEmpty then errors += "не задано ни одного профиля"

    if config.defaultProfile.trim.isEmpty then
      errors += "не указан профиль по умолчанию (defaultProfile)"
    else if !config.hasProfile(config.defaultProfile) then
      errors += s"профиль по умолчанию '${config.defaultProfile}' не существует"

    for profile <- config.profiles.values.toList do
      val profileResult = validateProfile(profile)
      for message <- profileResult.errors do errors += message
      for message <- profileResult.warnings do warnings += message

    ValidationResult(errors.result(), warnings.result())

  def validateProfile(profile: Profile): ValidationResult =
    val errors = List.newBuilder[String]
    val warnings = List.newBuilder[String]

    if profile.name.trim.isEmpty then errors += "имя профиля не указано"

    if profile.externalIpTargets.isEmpty then
      errors += s"профиль '${profile.name}': не задано ни одной внешней цели (externalIpTargets)"
    else
      for target <- profile.externalIpTargets do
        if !Format.isIpAddress(target) then
          errors += s"профиль '${profile.name}': внешний адрес '$target' записан в неправильном формате"

    if !profile.gatewayIsAuto && !Format.isIpAddress(profile.gateway) then
      errors += s"профиль '${profile.name}': адрес шлюза '${profile.gateway}' записан в неправильном формате"

    for url <- profile.httpTargets do
      if !Format.isHttpUrl(url) then
        errors += s"профиль '${profile.name}': HTTP-адрес '$url' записан в неправильном формате"

    if profile.pingCount < 1 then
      errors += s"профиль '${profile.name}': количество пакетов меньше единицы (pingCount)"

    if profile.timeoutMilliseconds < 1 then
      errors += s"профиль '${profile.name}': время ожидания меньше единицы (timeoutMilliseconds)"

    if profile.maximumRouteHops < 1 then
      errors += s"профиль '${profile.name}': максимальное количество переходов меньше единицы (maximumRouteHops)"

    val latency = profile.thresholds
    if latency.warningLatencyMilliseconds > latency.criticalLatencyMilliseconds then
      errors += s"профиль '${profile.name}': порог предупреждения по задержке больше критического"
    if latency.warningPacketLossPercent > latency.criticalPacketLossPercent then
      errors += s"профиль '${profile.name}': порог предупреждения по потерям больше критического"
    if latency.warningPacketLossPercent < 0.0 || latency.warningPacketLossPercent > 100.0 then
      errors += s"профиль '${profile.name}': порог потерь вне диапазона от 0 до 100"
    if latency.criticalPacketLossPercent < 0.0 || latency.criticalPacketLossPercent > 100.0 then
      errors += s"профиль '${profile.name}': критический порог потерь вне диапазона от 0 до 100"
    if latency.warningLatencyMilliseconds < 0 then
      errors += s"профиль '${profile.name}': порог задержки не может быть отрицательным"
    if latency.warningHttpTimeMilliseconds < 0 then
      errors += s"профиль '${profile.name}': порог времени HTTP-запроса не может быть отрицательным"

    if profile.dnsNames.isEmpty then
      warnings += s"профиль '${profile.name}': не заданы доменные имена, проверка DNS будет пропущена"
    if profile.httpTargets.isEmpty then
      warnings += s"профиль '${profile.name}': не заданы веб-ресурсы, проверка HTTP будет пропущена"
    if profile.traceTarget.trim.isEmpty then
      warnings += s"профиль '${profile.name}': не задан узел трассировки, проверка маршрута будет пропущена"

    ValidationResult(errors.result(), warnings.result())
