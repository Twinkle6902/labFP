package netdiag

import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets
import java.nio.file.{Path, Paths}
import netdiag.effect.IO
import netdiag.cli.ConsoleApp
import netdiag.config.{AppConfig, ConfigLoader, ConfigValidator, ValidationResult}
import netdiag.log.Logger
import netdiag.os.OsDetector
import netdiag.process.SystemCommandRunner


object Main:

  private val defaultConfigName = "config.json"

  def main(arguments: Array[String]): Unit =
    val exitCode = program(arguments.toList).run()
    if exitCode != 0 then System.exit(exitCode)

  def program(arguments: List[String]): IO[Int] =
    for
      configPath <- IO.delay(resolveConfigPath(arguments))
      _ <- IO.delay(System.err.println(s"Конфигурационный файл: $configPath"))
      loaded <- ConfigLoader.load(configPath)
      code <- loaded match
        case Left(error) => IO.delay {
          System.err.println("Ошибка конфигурации:")
          error.describe.foreach(line => System.err.println(s"  $line"))
          1
        }
        case Right(config) => start(configPath, config)
    yield code

  private def start(configPath: Path, config: AppConfig): IO[Int] =
    IO.delay(Logger.create(resolve(configPath, config.logFile))).flatMap { logger =>
      var completedNormally = false
      val shutdownHook = new Thread(() =>
        if !completedNormally then logger.info("Приложение остановлено пользователем"))
      val application = for
        _ <- IO.delay {
          val validation = ConfigValidator.validate(config)
          logger.info("Запуск приложения")
          logger.info(s"Обнаруженная система: ${OsDetector.platformDescription}")
          reportValidation(validation)
          logConfig(config, validation, logger)
          Runtime.getRuntime.addShutdownHook(shutdownHook)
        }
        reader <- IO.delay(consoleInputReader())
        created <- ConsoleApp.create(configPath, new SystemCommandRunner(logger), logger, reader, System.out)
        code <- created match
          case Left(error) => IO.delay {
            error.describe.foreach(line => System.err.println(s"Ошибка: $line"))
            1
          }
          case Right(app) => app.run().map(_ => 0)
      yield code

      application.handleErrorWith(error => IO.delay {
        logger.error("Непредвиденная ошибка", error)
        System.err.println(s"Непредвиденная ошибка: ${error.getMessage}")
        2
      }).guarantee(IO.delay {
        completedNormally = true
        try Runtime.getRuntime.removeShutdownHook(shutdownHook)
        catch case _: IllegalStateException => ()
        logger.close()
      })
    }

  def resolveConfigPath(arguments: List[String]): Path =
    arguments match
      case value :: _ => Paths.get(value).toAbsolutePath
      case Nil        => Paths.get(defaultConfigName).toAbsolutePath

  private def consoleInputReader(): BufferedReader =
    val console = System.console()
    val charset =
      if console == null then StandardCharsets.UTF_8
      else console.charset()
    new BufferedReader(new InputStreamReader(System.in, charset))

  private def reportValidation(validation: ValidationResult): Unit =
    if !validation.isValid then
      System.err.println("В конфигурации найдены ошибки:")
      for line <- validation.describe do System.err.println(line)
      System.err.println("Приложение продолжит работу с этими настройками.")

  private def logConfig(config: AppConfig, validation: ValidationResult, logger: Logger): Unit =
    logger.info(s"Конфигурация загружена: профилей=${config.profileNames.size}, " +
      s"профиль по умолчанию=${config.defaultProfile}")
    if validation.isValid then logger.info("Проверка конфигурации: ошибок нет")
    else
      logger.warn(s"Проверка конфигурации: ${validation.errors.size} ошибок, " +
        s"${validation.warnings.size} предупреждений")

  private def resolve(configPath: Path, value: String): Path =
    val path = Paths.get(value.trim)
    if path.isAbsolute then path
    else
      val parent = configPath.getParent
      if parent == null then path else parent.resolve(path)
