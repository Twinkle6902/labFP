package netdiag

import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets
import java.nio.file.{Path, Paths}
import netdiag.cli.ConsoleApp
import netdiag.config.{AppConfig, ConfigException, ConfigLoader, ConfigValidator, ValidationResult}
import netdiag.log.Logger
import netdiag.os.OsDetector
import netdiag.process.SystemCommandRunner


object Main:

  private val defaultConfigName = "config.json"

  def main(arguments: Array[String]): Unit =
    val configPath = resolveConfigPath(arguments.toList)
    System.err.println(s"Конфигурационный файл: $configPath")

    val (initialConfig, validation) = loadConfig(configPath)
    val logger = Logger.create(resolve(configPath, initialConfig.logFile))
    logger.info("Запуск приложения")
    logger.info(s"Обнаруженная система: ${OsDetector.platformDescription}")
    logConfig(initialConfig, validation, logger)

    var completedNormally = false
    Runtime.getRuntime.addShutdownHook(new Thread(() =>
      if !completedNormally then logger.info("Приложение остановлено пользователем")
    ))

    try
      val reader = consoleInputReader()
      val app = new ConsoleApp(configPath, new SystemCommandRunner(logger), logger, reader, System.out)
      app.run()
      completedNormally = true
    catch
      case error: ConfigException =>
        logger.error("Приложение завершено из-за ошибки конфигурации", error)
        System.err.println(s"Ошибка конфигурации: ${error.getMessage}")
        completedNormally = true
        System.exit(1)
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

  private def loadConfig(configPath: Path): (AppConfig, ValidationResult) =
    val config = ConfigLoader.load(configPath)
    val validation = ConfigValidator.validate(config)
    if !validation.isValid then
      System.err.println("В конфигурации найдены ошибки:")
      for line <- validation.describe do System.err.println(line)
      System.err.println("Приложение продолжит работу с этими настройками.")
    (config, validation)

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
