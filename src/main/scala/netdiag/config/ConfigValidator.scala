package netdiag.config

import netdiag.error.{ConfigIssue, ProfileIssue, ProfileProblem, ValidationIssue}

object Format:

  def isIpv4(address: String): Boolean =
    val parts = address.trim.split("\\.", -1)
    parts.length == 4 && parts.forall { part =>
      part.nonEmpty &&
      part.forall(character => character >= '0' && character <= '9') &&
      part.toIntOption.exists(number => number >= 0 && number <= 255)
    }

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

case class ValidationResult(errors: List[ValidationIssue], warnings: List[ValidationIssue]):
  def isValid: Boolean = errors.isEmpty
  def hasWarnings: Boolean = warnings.nonEmpty

  def describe: List[String] =
    errors.map(issue => s"  ошибка: ${issue.describe}") ++
      warnings.map(issue => s"  предупреждение: ${issue.describe}")

object ConfigValidator:

  def validate(config: AppConfig): ValidationResult =
    val baseErrors = List[Option[ValidationIssue]](
      Option.when(config.logFile.trim.isEmpty)(ConfigIssue.EmptyLogFile),
      Option.when(config.historyFile.trim.isEmpty)(ConfigIssue.EmptyHistoryFile),
      Option.when(config.reportDirectory.trim.isEmpty)(ConfigIssue.EmptyReportDirectory),
      Option.when(config.profiles.isEmpty)(ConfigIssue.NoProfiles),
      defaultProfileProblem(config)
    ).flatten

    val profileResults = config.profiles.values.toList.map(validateProfile)

    ValidationResult(
      baseErrors ++ profileResults.flatMap(result => result.errors),
      profileResults.flatMap(result => result.warnings)
    )

  private def defaultProfileProblem(config: AppConfig): Option[ValidationIssue] =
    if config.defaultProfile.trim.isEmpty then Some(ConfigIssue.EmptyDefaultProfile)
    else Option.when(!config.hasProfile(config.defaultProfile))(ConfigIssue.DefaultProfileMissing(config.defaultProfile))

  def validateProfile(profile: Profile): ValidationResult =
    val latency = profile.thresholds

    val externalTargetProblems =
      if profile.externalIpTargets.isEmpty then List(ProfileProblem.NoExternalTargets)
      else profile.externalIpTargets.filterNot(Format.isIpAddress).map(ProfileProblem.BadExternalTarget(_))

    val gatewayProblems = profile.gateway match
      case Gateway.Auto => List.empty
      case Gateway.Address(value) =>
        Option.when(!Format.isIpAddress(value))(ProfileProblem.BadGateway(value)).toList

    val httpProblems = profile.httpTargets.filterNot(Format.isHttpUrl).map(ProfileProblem.BadHttpUrl(_))

    val nameProblems = Option.when(profile.name.trim.isEmpty)(ProfileProblem.EmptyName).toList

    val limitProblems = List[Option[ProfileProblem]](
      Option.when(profile.pingCount < 1)(ProfileProblem.PingCountTooSmall),
      Option.when(profile.timeoutMilliseconds < 1)(ProfileProblem.TimeoutTooSmall),
      Option.when(profile.maximumRouteHops < 1)(ProfileProblem.HopsTooSmall),
      Option.when(latency.warningLatencyMilliseconds > latency.criticalLatencyMilliseconds)(
        ProfileProblem.WarningLatencyAboveCritical
      ),
      Option.when(latency.warningPacketLossPercent > latency.criticalPacketLossPercent)(
        ProfileProblem.WarningLossAboveCritical
      ),
      Option.when(latency.warningPacketLossPercent < 0.0 || latency.warningPacketLossPercent > 100.0)(
        ProfileProblem.WarningLossOutOfRange
      ),
      Option.when(latency.criticalPacketLossPercent < 0.0 || latency.criticalPacketLossPercent > 100.0)(
        ProfileProblem.CriticalLossOutOfRange
      ),
      Option.when(latency.warningLatencyMilliseconds < 0)(ProfileProblem.NegativeLatency),
      Option.when(latency.warningHttpTimeMilliseconds < 0)(ProfileProblem.NegativeHttpTime)
    ).flatten

    val problems = nameProblems ++ externalTargetProblems ++ gatewayProblems ++ httpProblems ++ limitProblems

    val warnings = List[Option[ProfileProblem]](
      Option.when(profile.dnsNames.isEmpty)(ProfileProblem.DnsNamesMissing),
      Option.when(profile.httpTargets.isEmpty)(ProfileProblem.HttpTargetsMissing),
      Option.when(profile.traceTarget.isEmpty)(ProfileProblem.TraceTargetMissing)
    ).flatten

    ValidationResult(
      problems.map(problem => ProfileIssue(profile.name, problem)),
      warnings.map(problem => ProfileIssue(profile.name, problem))
    )
