package netdiag.check

import netdiag.effect.IO

import netdiag.log.Logger
import netdiag.os.OsDetector
import netdiag.process.{ToolLocator, ToolReport}

//проверка системных утилит
object ToolAvailabilityCheck:

  def run(logger: Logger): IO[ToolReport] = IO.delay(perform(logger))

  private def perform(logger: Logger): ToolReport =
    logger.info("Проверка системных утилит:")
    val report = ToolLocator.check(OsDetector.requiredTools)
    for line <- report.describe do logger.info(line)
    logger.info(s"Проверка утилит завершена: ${report.summary}")
    if report.missing.isEmpty then ()
    else
      logger.warn(s"Не найдены утилиты: ${report.missingNames.mkString(", ")}")
      for line <- report.unavailableMessage do logger.warn(line)
    report
