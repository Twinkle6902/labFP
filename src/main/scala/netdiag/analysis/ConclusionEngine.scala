package netdiag.analysis

import netdiag.check.DiagnosticChecks
import netdiag.config.Thresholds
import netdiag.model.*

//формирование заключения
object ConclusionEngine:


  def build(checks: DiagnosticChecks, thresholds: Thresholds, warnings: List[String] = Nil): Conclusion =
    if checks.results.isEmpty then nothingRun(warnings)
    else if someCheckUnavailable(checks) then unavailableCheck(checks)
    else if interfaceDataMissing(checks) then unknown(
      List("не удалось получить сведения о сетевых интерфейсах"),
      List("Проверьте, что утилита ipconfig запускается в системе"),
      warnings
    )
    else if localConfigurationBroken(checks) then interfaceProblem(checks)
    else if dataContradictsItself(checks) then contradictory(checks)
    else if gatewayIsDown(checks) then gatewayProblem(checks)
    else if internetIsDown(checks) then internetProblem(checks)
    else if dnsIsBroken(checks) then dnsProblem(checks)
    else if siteIsDown(checks) then siteProblem(checks)
    else if connectionIsUnstable(checks, thresholds) then unstableProblem(checks, thresholds)
    else if dataIsUnclear(checks) then contradictory(checks)
    else healthy(checks)


  private def someCheckUnavailable(checks: DiagnosticChecks): Boolean =
    checks.results.exists(result => result.status == CheckStatus.Unavailable)

  private def interfaceDataMissing(checks: DiagnosticChecks): Boolean =
    checks.interfaceResult.isEmpty

  //результаты противоречат друг другу
  private def dataContradictsItself(checks: DiagnosticChecks): Boolean =
    val silentGateway = checks.gatewayPings.nonEmpty && !gatewayAnswers(checks)
    val deadExternal = checks.externalPings.nonEmpty && !externalAnswers(checks)
    (silentGateway && externalAnswers(checks)) ||
      (deadExternal && (dnsWorks(checks) || httpWorks(checks)))

  private def localConfigurationBroken(checks: DiagnosticChecks): Boolean =
    checks.interfaceResult.exists { interfaces =>
      interfaces.activeWithAddress.isEmpty || !interfaces.defaultRoutePresent
    }

  private def gatewayIsDown(checks: DiagnosticChecks): Boolean =
    checks.gatewayPings.nonEmpty && !gatewayAnswers(checks) &&
      (checks.externalPings.isEmpty || !externalAnswers(checks))

  private def internetIsDown(checks: DiagnosticChecks): Boolean =
    gatewayAnswers(checks) && checks.externalPings.nonEmpty && !externalAnswers(checks) &&
      !dnsWorks(checks) && !httpWorks(checks)

  private def dnsIsBroken(checks: DiagnosticChecks): Boolean =
    gatewayAnswers(checks) && externalAnswers(checks) && checks.dnsResults.nonEmpty && !dnsWorks(checks)

  private def siteIsDown(checks: DiagnosticChecks): Boolean =
    gatewayAnswers(checks) && externalAnswers(checks) && dnsWorks(checks) &&
      checks.httpResults.exists(result => !result.gotResponse)

  private def connectionIsUnstable(checks: DiagnosticChecks, thresholds: Thresholds): Boolean =
    allPings(checks).exists(ping => ping.unstable || isSlow(ping, thresholds)) ||
      dnsAnswersDiffer(checks) ||
      routeIsNoisy(checks)

  //проблема не найдена но часть проверок имеет варны
  private def dataIsUnclear(checks: DiagnosticChecks): Boolean =
    checks.results.exists(result => result.status == CheckStatus.Warning) ||
      !checks.complete

  //простые признаки
  private def allPings(checks: DiagnosticChecks): List[PingResult] =
    checks.gatewayPings ++ checks.externalPings

  private def gatewayAnswers(checks: DiagnosticChecks): Boolean =
    checks.gatewayPings.exists(ping => ping.answered)

  private def externalAnswers(checks: DiagnosticChecks): Boolean =
    checks.externalPings.exists(ping => ping.answered)

  private def dnsWorks(checks: DiagnosticChecks): Boolean =
    checks.dnsResults.nonEmpty && checks.dnsResults.forall(result => result.resolved)

  private def httpWorks(checks: DiagnosticChecks): Boolean =
    checks.httpResults.nonEmpty && checks.httpResults.forall(result => result.gotResponse)

  private def dnsAnswersDiffer(checks: DiagnosticChecks): Boolean =
    checks.dnsResults.exists(result => result.repeatedMatches.contains(false))

  private def routeIsNoisy(checks: DiagnosticChecks): Boolean =
    checks.traceResult.exists(result => result.reachedTarget && result.status == CheckStatus.Warning)

  private def isSlow(ping: PingResult, thresholds: Thresholds): Boolean =
    ping.avgMs.exists(value => value >= thresholds.warningLatencyMilliseconds) ||
      ping.maxMs.exists(value => value >= thresholds.warningLatencyMilliseconds)


  //заключения
  private def healthy(checks: DiagnosticChecks): Conclusion =
    Conclusion(
      kind = ConclusionKind.Healthy,
      title = "проблем с подключением не обнаружено",
      details = List(
        "активный интерфейс настроен, маршрут по умолчанию есть",
        describePings(checks.gatewayPings, "шлюз"),
        describePings(checks.externalPings, "внешние узлы"),
        describeDns(checks),
        describeHttp(checks)
      ).filter(line => line.nonEmpty),
      recommendations = List.empty
    )

  private def interfaceProblem(checks: DiagnosticChecks): Conclusion =
    checks.interfaceResult match
      case None =>
        unknown(
          List("не удалось получить сведения о сетевых интерфейсах"),
          List("Проверьте, что утилита ipconfig запускается в системе"),
          checks.warnings
        )
      case Some(interfaces) =>
        val details =
          List(
            Option.when(interfaces.activeWithAddress.isEmpty)("активный интерфейс с IP-адресом не найден"),
            Option.when(interfaces.activeWithAddress.nonEmpty)(
              s"интерфейс с адресом: ${interfaces.activeWithAddress.head.name}"
            ),
            Option.when(!interfaces.defaultRoutePresent)("маршрут по умолчанию не найден")
          ).flatten
        Conclusion(
          kind = ConclusionKind.NoInterfaceConfigured,
          title = "локальная сетевая конфигурация",
          details = details,
          recommendations = List(
            "проверьте, включены ли сетевой кабель или Wi-Fi",
            "убедитесь, что на интерфейсе получен IP-адрес",
            "проверьте настройки протокола IPv4 в свойствах подключения"
          )
        )

  private def gatewayProblem(checks: DiagnosticChecks): Conclusion =
    val target = gatewayTarget(checks)
    Conclusion(
      kind = ConclusionKind.GatewayUnavailable,
      title = "недоступен локальный шлюз",
      details = List(
        s"адрес шлюза: $target",
        "шлюз не отвечает на ping",
        "внешние узлы также недоступны"
      ) ++ pingDetails(checks),
      recommendations = List(
        "проверьте, подключены ли кабель или Wi-Fi",
        "перезагрузите роутер и проверьте его индикаторы",
        "проверьте локальные настройки сети и адрес шлюза в профиле"
      )
    )

  private def internetProblem(checks: DiagnosticChecks): Conclusion =
    Conclusion(
      kind = ConclusionKind.NoInternetAccess,
      title = "локальная сеть работает, но доступа в интернет нет",
      details = List(
        s"шлюз ${gatewayTarget(checks)} отвечает",
        "внешние IP-адреса не отвечают"
      ) ++ pingDetails(checks) ++ List(
        "DNS-запросы не выполняются",
        "веб-ресурсы недоступны"
      ),
      recommendations = List(
        "проверьте, не включена ли блокировка доступа в интернет у роутера",
        "проверьте настройки провайдера и состояние подписки",
        "попробуйте проверить связь с другого устройства этой сети"
      )
    )

  private def dnsProblem(checks: DiagnosticChecks): Conclusion =
    Conclusion(
      kind = ConclusionKind.PossibleDnsProblem,
      title = "возможна проблема с DNS",
      details = List(
        "шлюз и внешние узлы доступны",
        "доменное имя не разрешается: " + describeDns(checks),
        "HTTP-запросы по доменному имени не выполняются"
      ),
      recommendations = List(
        "проверьте адреса DNS-серверов, полученные от провайдера",
        "попробуйте временно указать публичный DNS-сервер, например 8.8.8.8",
        "проверьте, не блокируется ли DNS на роутере или в сети"
      )
    )

  private def siteProblem(checks: DiagnosticChecks): Conclusion =
    val targets = checks.httpResults.filter(result => !result.gotResponse).map(_.target)
    Conclusion(
      kind = ConclusionKind.PossibleSiteProblem,
      title = "возможна проблема с конкретным сайтом",
      details = List(
        "шлюз, внешние узлы и DNS работают",
        s"не отвечают ресурсы: ${targets.mkString(", ")}"
      ) ++ checks.httpResults.filter(_.gotResponse).map(result =>
        s"для сравнения получен ответ: ${result.target} (код ${result.code.getOrElse("нет")})"
      ),
      recommendations = List(
        "проверьте доступность сайта с другого устройства или в браузере",
        "проверьте, не требует ли ресурс авторизации или региона",
        "повторите проверку позже: ресурс может быть временно недоступен"
      )
    )

  private def unstableProblem(checks: DiagnosticChecks, thresholds: Thresholds): Conclusion =
    val pingReasons = allPings(checks).flatMap { ping =>
      List(
        Option.when(ping.lossPercent > 0.0)(s"потери до ${ping.target}: ${percent(ping.lossPercent)}"),
        Option.when(isSlow(ping, thresholds))(
          s"задержка до ${ping.target}: средняя ${millis(ping.avgMs)}, максимальная ${millis(ping.maxMs)}"
        )
      ).flatten
    }
    val reasons = pingReasons ++ List(
      Option.when(dnsAnswersDiffer(checks))("повторный DNS-запрос вернул другие адреса"),
      Option.when(routeIsNoisy(checks))("в трассировке видны скачки задержки между переходами")
    ).flatten
    Conclusion(
      kind = ConclusionKind.UnstableConnection,
      title = "нестабильное соединение",
      details = reasons,
      recommendations = List(
        "проверьте качество канала: Wi-Fi, загрузку процессора, потери в кабеле",
        "повторите диагностику и сравните результаты",
        "при больших потерях обратитесь к провайдеру"
      )
    )

  private def contradictory(checks: DiagnosticChecks): Conclusion =
    val gatewayDetails =
      List(
        Option.when(checks.gatewayPings.nonEmpty && !gatewayAnswers(checks) && externalAnswers(checks))(
          s"шлюз ${gatewayTarget(checks)} не отвечает, но внешние узлы доступны"
        ),
        Option.when(checks.gatewayPings.nonEmpty && !gatewayAnswers(checks) && externalAnswers(checks))(
          "возможно, в профиле указан не тот шлюз"
        )
      ).flatten
    val incomplete = List(
      Option.when(!checks.complete)("часть проверок выполнена не полностью или их вывод не распознан")
    ).flatten
    val fromWarnings = checks.results
      .filter(result => result.status == CheckStatus.Warning && result.warnings.nonEmpty)
      .map(result => result.warnings.head)
    val found = gatewayDetails ++ incomplete ++ fromWarnings
    val details =
      if found.nonEmpty then found
      else List("результаты проверок не позволяют однозначно определить проблему")
    Conclusion(
      kind = ConclusionKind.Unknown,
      title = "однозначно определить проблему не удалось",
      details = details,
      recommendations = List(
        "повторите диагностику: результат может быть временным",
        "сравните с предыдущими запусками в истории",
        "передайте подробный отчёт специалисту"
      )
    )

  private def unavailableCheck(checks: DiagnosticChecks): Conclusion =
    val unavailable = checks.results.filter(result => result.status == CheckStatus.Unavailable)
    val names = unavailable.map(result => result.typeLabel).distinct
    Conclusion(
      kind = ConclusionKind.Unknown,
      title = "диагностика выполнена не полностью",
      details = List(s"не удалось выполнить проверки: ${names.mkString(", ")}") ++ unavailable.flatMap(_.warnings).distinct,
      recommendations = List(
        "проверьте, что утилиты Windows доступны в системе",
        "повторите диагностику после устранения причины"
      )
    )

  private def nothingRun(warnings: List[String]): Conclusion =
    Conclusion(
      kind = ConclusionKind.Unknown,
      title = "проверки не выполнялись",
      details = List("в профиле нет адресов для проверки"),
      recommendations = List("задайте цели проверок в профиле") ++ warnings.take(3)
    )

  private def unknown(
      details: List[String],
      recommendations: List[String],
      warnings: List[String]
  ): Conclusion =
    Conclusion(
      kind = ConclusionKind.Unknown,
      title = "однозначно определить проблему не удалось",
      details = details,
      recommendations = recommendations ++ warnings.take(3)
    )



  private def gatewayTarget(checks: DiagnosticChecks): String =
    checks.gatewayPings.headOption.map(_.target).getOrElse("не определён")

  private def percent(value: Double): String =
    f"$value%.0f %%"

  private def millis(value: Option[Long]): String =
    value match
      case Some(number) => s"$number мс"
      case None         => "нет данных"

  private def describePings(pings: List[PingResult], name: String): String =
    if pings.isEmpty then s"$name: проверка не выполнялась"
    else
      val lines = pings.map(ping =>
        s"$name ${ping.target}: потери ${percent(ping.lossPercent)}, средняя задержка ${millis(ping.avgMs)}"
      )
      lines.mkString("; ")

  private def pingDetails(checks: DiagnosticChecks): List[String] =
    checks.externalPings.map { ping =>
      if ping.answered then
        s"внешний узел ${ping.target} отвечает, средняя задержка ${millis(ping.avgMs)}"
      else s"внешний узел ${ping.target} не отвечает"
    }

  private def describeDns(checks: DiagnosticChecks): String =
    if checks.dnsResults.isEmpty then "проверка DNS не выполнялась"
    else
      val failed = checks.dnsResults.filter(result => !result.resolved)
      if failed.isEmpty then s"имена разрешены: ${checks.dnsResults.map(_.target).mkString(", ")}"
      else s"не разрешены: ${failed.map(_.target).mkString(", ")}"

  private def describeHttp(checks: DiagnosticChecks): String =
    if checks.httpResults.isEmpty then "проверка веб-ресурсов не выполнялась"
    else
      val failed = checks.httpResults.filter(result => !result.gotResponse)
      if failed.isEmpty then s"веб-ресурсы отвечают: ${checks.httpResults.map(_.target).mkString(", ")}"
      else s"не отвечают: ${failed.map(_.target).mkString(", ")}"
