package netdiag.config

import netdiag.error.ProfileError

// cоздание нового профиля по вопросам пользователя

object ProfileFactory:


  def create(ask: String => String, out: String => Unit): Either[ProfileError, Profile] =
    out("Создание нового профиля. Чтобы отменить, оставьте имя профиля пустым.")

    val name = ask("Имя профиля: ").trim
    if name.isEmpty then
      return Left(ProfileError.Cancelled)
    if !name.forall(isNameSymbol) then
      return Left(ProfileError.InvalidName(name))

    val description = ask("Описание: ").trim
    val gateway = ask("Шлюз (auto или адрес): ").trim

    val externalIpTargets = askList(ask, "Внешние IP-адреса через пробел: ")
    val dnsNames = askList(ask, "Домены для проверки DNS через пробел: ")
    val httpTargets = askList(ask, "HTTP-ресурсы через пробел: ")
    val traceTarget = ask("Узел для трассировки: ").trim

    val pingCount = askInt(ask, out, "Количество пакетов для ping: ", 10)
    val timeout = askInt(ask, out, "Время ожидания, мс: ", 2000)
    val hops = askInt(ask, out, "Максимум переходов при трассировке: ", 20)

    val warningLatency = askInt(ask, out, "Порог предупреждения по задержке, мс: ", 100)
    val criticalLatency = askInt(ask, out, "Критический порог по задержке, мс: ", 300)
    val warningLoss = askDouble(ask, out, "Порог предупреждения по потерям, %: ", 5.0)
    val criticalLoss = askDouble(ask, out, "Критический порог по потерям, %: ", 20.0)
    val warningHttp = askInt(ask, out, "Порог времени HTTP-запроса, мс: ", 2000)

    val thresholds = Thresholds(
      warningLatencyMilliseconds = warningLatency,
      criticalLatencyMilliseconds = criticalLatency,
      warningPacketLossPercent = warningLoss,
      criticalPacketLossPercent = criticalLoss,
      warningHttpTimeMilliseconds = warningHttp
    )

    val profile = Profile(
      name = name,
      description = description,
      gateway =
        if gateway.isEmpty || gateway.toLowerCase == "auto" then Gateway.Auto
        else Gateway.Address(gateway),
      externalIpTargets = externalIpTargets,
      dnsNames = dnsNames,
      httpTargets = httpTargets,
      traceTarget = if traceTarget.isEmpty then None else Some(traceTarget),
      pingCount = pingCount,
      timeoutMilliseconds = timeout,
      maximumRouteHops = hops,
      thresholds = thresholds
    )

    val validation = ConfigValidator.validateProfile(profile)
    if validation.isValid then Right(profile) else Left(ProfileError.InvalidProfile(validation.errors))

  private def isNameSymbol(character: Char): Boolean =
    character.isLetterOrDigit || character == '-' || character == '_'

  private def askList(ask: String => String, question: String): List[String] =
    val answer = ask(question).trim
    if answer.isEmpty then List.empty
    else answer.split("\\s+").toList

  private def askInt(ask: String => String, out: String => Unit, question: String, default: Int): Int =
    val answer = ask(question).trim
    answer.toIntOption match
      case Some(value) => value
      case None =>
        if answer.nonEmpty then out(s"$answer не является числом, использовано значение $default.")
        default

  private def askDouble(ask: String => String, out: String => Unit, question: String, default: Double): Double =
    val answer = ask(question).trim
    answer.toDoubleOption match
      case Some(value) => value
      case None =>
        if answer.nonEmpty then out(s"$answer не является числом, использовано значение $default.")
        default
