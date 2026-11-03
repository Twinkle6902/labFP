package netdiag

import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets
import java.nio.file.{Path, Paths}
import netdiag.cli.ConsoleApp
import netdiag.config.{AppConfig, ConfigLoader, ConfigValidator, ValidationResult}
import netdiag.log.Logger
import netdiag.os.OsDetector
import netdiag.process.SystemCommandRunner


object Main:

  private val defaultConfigName = "config.json"

  def main(arguments: Array[String]): Unit =
    val configPath = resolveConfigPath(arguments.toList)
    System.err.println(s"Конфигурационный файл: $configPath")

    ConfigLoader.load(configPath) match
      case Left(error) =>
        System.err.println("Ошибка конфигурации:")
        for line <- error.describe do System.err.println(s"  $line")
        System.exit(1)
      case Right(initialConfig) =>
        start(configPath, initialConfig)

  private def start(configPath: Path, initialConfig: AppConfig): Unit =
    val validation = ConfigValidator.validate(initialConfig)
    val logger = Logger.create(resolve(configPath, initialConfig.logFile))
    logger.info("Запуск приложения")
    logger.info(s"Обнаруженная система: ${OsDetector.platformDescription}")
    reportValidation(validation)
    logConfig(initialConfig, validation, logger)

    var completedNormally = false
    Runtime.getRuntime.addShutdownHook(new Thread(() =>
      if !completedNormally then logger.info("Приложение остановлено пользователем")
    ))

    try
      val reader = consoleInputReader()
      ConsoleApp.create(configPath, new SystemCommandRunner(logger), logger, reader, System.out) match
        case Left(error) =>
          for line <- error.describe do System.err.println(s"Ошибка: $line")
          completedNormally = true
          System.exit(1)
        case Right(app) =>
          app.run()
          completedNormally = true
    catch
      case error: Exception =>
        logger.error("Непредвиденная ошибка", error)
        System.err.println(s"Непредвиденная ошибка: ${error.getMessage}")
        completedNormally = true
        System.exit(2)
    finally
      logger.close()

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
