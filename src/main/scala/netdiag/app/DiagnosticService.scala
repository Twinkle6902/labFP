package netdiag.app

import java.nio.file.Path
import java.time.Instant
import netdiag.analysis.ConclusionEngine
import netdiag.check.{CheckRunner, DiagnosticChecks}
import netdiag.config.Profile
import netdiag.error.{AppError, HistoryError, ReportError}
import netdiag.log.Logger
import netdiag.model.{CheckResult, Conclusion, DiagnosticSession}
import netdiag.os.OsDetector
import netdiag.process.{CommandRunner, ToolReport}
import netdiag.report.{HistoryStore, ReportBuilder}

case class Diagnosis(session: DiagnosticSession, checks: DiagnosticChecks):

  def conclusion: Conclusion = session.conclusion

class DiagnosticService(
    runner: CommandRunner,
    history: HistoryStore,
    reportDirectory: Path,
    logger: Logger
):

  def run(
      profile: Profile,
      tools: ToolReport,
      onCheck: CheckResult => Unit
  ): Either[AppError, Diagnosis] =
    val startedAt = Instant.now()
    val checks = new CheckRunner(runner, logger).run(profile, tools, onCheck)
    val conclusion = ConclusionEngine.build(checks, profile.thresholds)
    val finishedAt = Instant.now()
    logger.info(s"Заключение: ${conclusion.title}")

    history.nextId().map { id =>
      val session = DiagnosticSession(
        id = id,
        startedAt = startedAt,
        finishedAt = finishedAt,
        profileName = profile.name,
        os = OsDetector.platformDescription,
        checks = checks.results,
        conclusion = conclusion,
        warnings = missingToolsWarning(tools)
      )
      Diagnosis(session, checks)
    }

  def withResult(checks: Option[DiagnosticChecks], tools: ToolReport, result: CheckResult): DiagnosticChecks =
    checks match
      case None => DiagnosticChecks(tools, List(result))
      case Some(existing) =>
        val updated = existing.results.filterNot(check => check.checkType == result.checkType) :+ result
        DiagnosticChecks(tools, updated)

  def remember(session: DiagnosticSession): Either[HistoryError, Unit] =
    history.append(session)

  def writeReport(session: DiagnosticSession): Either[ReportError, Path] =
    ReportBuilder.save(reportDirectory, session, logger)

  private def missingToolsWarning(tools: ToolReport): List[String] =
    Option.when(tools.missing.nonEmpty)(
      s"часть проверок недоступна: не найдены утилиты ${tools.missingNames.mkString(", ")}"
    ).toList
