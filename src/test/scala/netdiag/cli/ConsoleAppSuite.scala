package netdiag.cli

import java.io.{BufferedReader, ByteArrayOutputStream, PipedReader, PipedWriter, PrintStream, StringReader}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import netdiag.check.{CheckFixtures, FakeCommandRunner}
import netdiag.config.{AppConfig, ConfigLoader}
import netdiag.log.Logger
import munit.FunSuite

/**
 * Проверка работы консольного приложения целиком:
 * ввод команд, вывод, история и отчёты.
 */
class ConsoleAppSuite extends FunSuite:

  private val config: AppConfig = AppConfig(
    logFile = "app.log",
    historyFile = "history.json",
    reportDirectory = "reports",
    defaultProfile = "test",
    profiles = Map("test" -> CheckFixtures.profile)
  )

  test("до первой диагностики результатов ещё нет"):
    val (text, _, _) = runApp(List("results"))
    assert(text.contains("Диагностика ещё не выполнялась"))

  test("полная диагностика сохраняет историю и отчёт"):
    val (text, _, directory) = runApp(List("diagnose"))
    assert(text.contains("Полная диагностика по профилю: test"))
    assert(text.contains("Проверка системных утилит"))
    assert(text.contains("Результат №1 сохранён в историю"))
    assert(text.contains("Отчёт сохранён"))
    assert(Files.exists(directory.resolve("history.json")))
    val reports = Files.list(directory.resolve("reports")).toList
    assertEquals(reports.size, 1)

  test("диагностика выбранного профиля и неизвестного профиля"):
    val (text, _, _) = runApp(List("diagnose test", "diagnose нет-такого"))
    assert(text.contains("Полная диагностика по профилю: test"))
    assert(text.contains("Профиль 'нет-такого' не найден"))

  test("профиль выбирается командой use"):
    val (text, _, _) = runApp(List("use нет-такого", "use test"))
    assert(text.contains("Профиль 'нет-такого' не найден"))
    assert(text.contains("Текущий профиль: test"))

  test("результаты последнего запуска выводятся после диагностики"):
    val (text, _, _) = runApp(List("diagnose", "results"))
    assert(text.contains("Результаты последнего запуска"))
    assert(text.contains("Предполагаемая проблема"))

  test("пустая история сообщается отдельно"):
    val (text, _, _) = runApp(List("history"))
    assert(text.contains("История пуста"))

  test("история содержит сохранённые запуски"):
    val (text, _, _) = runApp(List("diagnose", "diagnose", "history"))
    assert(text.contains("Сохранённые запуски"))
    assert(text.contains("№1"))
    assert(text.contains("№2"))

  test("сравнение одинаковых запусков не находит изменений"):
    val (text, _, _) = runApp(List("diagnose", "diagnose", "compare 1 2"))
    assert(text.contains("существенных изменений не обнаружено"))

  test("сравнение неизвестных запусков объясняет ошибку"):
    val (text, _, _) = runApp(List("compare 1 2"))
    assert(text.contains("В истории нет указанных запусков"))

  test("отчёт без запуска не создаётся"):
    val (text, _, directory) = runApp(List("report"))
    assert(text.contains("Нет данных для отчёта"))
    assert(!Files.exists(directory.resolve("reports")))

  test("ошибки в командах показываются пользователю"):
    val (text, _, _) = runApp(List("абракадабра", "ping"))
    assert(text.contains("Ошибка: неизвестная команда: абракадабра"))
    assert(text.contains("не хватает параметра"))

  test("ping шлюза использует адрес из профиля"):
    val (text, runner, _) = runApp(List("ping gateway"))
    assert(runner.calls.toList.contains("ping 192.168.1.1"))
    assert(text.contains("192.168.1.1"))

  test("ping внешнего узла использует указанный адрес"):
    val (text, runner, _) = runApp(List("ping 1.1.1.1"))
    assert(runner.calls.toList.contains("ping 1.1.1.1"))
    assert(text.contains("1.1.1.1"))

  test("http без схемы отклоняется до запуска утилиты"):
    val (text, runner, _) = runApp(List("http example.com"))
    assert(text.contains("должен начинаться с http://"))
    assert(!runner.calls.toList.exists(call => call.startsWith("curl")))

  test("отдельные проверки попадают в результаты запуска"):
    val (text, _, _) = runApp(List("dns example.com", "http https://example.com", "trace example.com", "results"))
    assert(text.contains("Результаты последнего запуска"))
    assert(text.contains("example.com"))

  test("профили и справка выводятся по командам"):
    val (text, _, _) = runApp(List("profiles", "help"))
    assert(text.contains("Профиль: test"))
    assert(text.contains("diagnose [профиль]"))

  test("reload перечитывает конфигурационный файл"):
    val directory = Files.createTempDirectory("netdiag-reload")
    val configPath = directory.resolve("config.json")
    saveConfig(configPath, config)
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val input = new BufferedReader(new StringReader("reload\nprofiles\nexit\n"))
    val app = openApp(configPath, new FakeCommandRunner(CheckFixtures.responses()), input, stream)
    val office = CheckFixtures.profile.copy(name = "office", description = "Офис")
    saveConfig(configPath, config.withProfile(office))
    app.run()
    stream.flush()
    val text = output.toString(StandardCharsets.UTF_8)
    assert(text.contains("Конфигурация перечитана из файла"))
    assert(text.contains("Профиль: office"))

  test("reload с ошибочной конфигурацией оставляет прежние настройки"):
    val directory = Files.createTempDirectory("netdiag-reload-error")
    val configPath = directory.resolve("config.json")
    saveConfig(configPath, config)
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val input = new BufferedReader(new StringReader("reload\nexit\n"))
    val app = openApp(configPath, new FakeCommandRunner(CheckFixtures.responses()), input, stream)
    val broken = config.withDefaultProfile("нет-такого")
    saveConfig(configPath, broken)
    app.run()
    stream.flush()
    val text = output.toString(StandardCharsets.UTF_8)
    assert(text.contains("содержит ошибки"))
    assert(text.contains("Прежняя конфигурация осталась в силе"))

  test("newprofile создаёт профиль и сохраняет его в файл"):
    val (text, _, directory) = runApp(List("newprofile") ++ newProfileAnswers ++ List("profiles"))
    assert(text.contains("Создание нового профиля"))
    assert(text.contains("Профиль 'office' сохранён в конфигурационном файле."))
    assert(text.contains("Профиль: office"))
    val saved = loadConfig(directory.resolve("config.json"))
    assert(saved.hasProfile("office"))
    assertEquals(saved.profiles("office").description, "Офисный доступ")
    assertEquals(saved.profiles("office").pingCount, 10)

  test("newprofile с пустым именем отменяет создание"):
    val (text, _, _) = runApp(List("newprofile", ""))
    assert(text.contains("профиль не создан"))

  test("newprofile проверяет имя профиля"):
    val (text, _, _) = runApp(List("newprofile", "плохое имя"))
    assert(text.contains("недопустимые символы"))

  test("newprofile с неверным адресом шлюза показывает ошибки профиля"):
    val answers = List("home", "Дом", "не-адрес", "1.1.1.1", "example.com", "https://example.com", "example.com")
    val (text, _, _) = runApp(List("newprofile") ++ answers)
    assert(text.contains("Профиль не создан"))
    assert(text.contains("адрес шлюза"))

  test("newprofile не затирает правки конфигурации, сделанные извне"):
    val directory = Files.createTempDirectory("netdiag-newprofile-merge")
    val configPath = directory.resolve("config.json")
    saveConfig(configPath, config)
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val input = new BufferedReader(new StringReader((List("newprofile") ++ newProfileAnswers :+ "exit").mkString("\n")))
    val app = openApp(configPath, new FakeCommandRunner(CheckFixtures.responses()), input, stream)
    val changed = config.withProfile(CheckFixtures.profile.copy(dnsNames = List("my-dns.example.org")))
    saveConfig(configPath, changed)
    app.run()
    stream.flush()
    val saved = loadConfig(configPath)
    assert(saved.hasProfile("office"))
    assertEquals(saved.profiles("test").dnsNames, List("my-dns.example.org"))

  test("изменения конфигурации извне применяются после reload в текущей сессии"):
    val directory = Files.createTempDirectory("netdiag-reload-session")
    val configPath = directory.resolve("config.json")
    saveConfig(configPath, config)
    val runner = new FakeCommandRunner(CheckFixtures.responses())
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val writer = new PipedWriter()
    val input = new BufferedReader(new PipedReader(writer))
    val app = openApp(configPath, runner, input, stream)

    def send(line: String): Unit =
      writer.write(line + "\n")
      writer.flush()

    def waitFor(text: String): Unit =
      val deadline = System.nanoTime() + 10000L * 1000000L
      var seen = false
      while !seen && System.nanoTime() < deadline do
        seen = output.toString(StandardCharsets.UTF_8).contains(text)
        if !seen then Thread.sleep(50)
      assert(seen, s"не дождались текста: $text")

    val thread = new Thread(() => app.run(), "console-app-test")
    thread.start()
    try
      send("diagnose")
      waitFor("Полная диагностика по профилю: test")
      val changed = config.withProfile(CheckFixtures.profile.copy(dnsNames = List("my-dns.example.org")))
      saveConfig(configPath, changed)
      send("reload")
      waitFor("Конфигурация перечитана из файла")
      send("diagnose")
      send("exit")
    finally
      writer.close()
      thread.join(15000)
    val text = output.toString(StandardCharsets.UTF_8)
    assert(text.contains("my-dns.example.org"))

  test("повреждённый файл истории не останавливает приложение"):
    val directory = Files.createTempDirectory("netdiag-bad-history")
    val configPath = directory.resolve("config.json")
    saveConfig(configPath, config)
    Files.writeString(directory.resolve("history.json"), "это не json", StandardCharsets.UTF_8)
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val input = new BufferedReader(new StringReader("history\ncompare 1 2\nreport\nexit\n"))
    val app = openApp(configPath, new FakeCommandRunner(CheckFixtures.responses()), input, stream)
    app.run()
    stream.flush()
    val text = output.toString(StandardCharsets.UTF_8)
    assert(text.contains("Не удалось прочитать историю"))
    assert(text.contains("Нет данных для отчёта"))

  private def saveConfig(path: Path, value: AppConfig): Unit =
    ConfigLoader.save(path, value) match
      case Right(_)    => ()
      case Left(error) => fail(s"не удалось сохранить конфигурацию: ${error.describe.mkString("; ")}")

  private def loadConfig(path: Path): AppConfig =
    ConfigLoader.load(path) match
      case Right(value) => value
      case Left(error)  => fail(s"не удалось прочитать конфигурацию: ${error.describe.mkString("; ")}")

  private def openApp(
      configPath: Path,
      runner: netdiag.process.CommandRunner,
      input: BufferedReader,
      output: PrintStream
  ): ConsoleApp =
    ConsoleApp.create(configPath, runner, Logger.disabled, input, output) match
      case Right(app)  => app
      case Left(error) => fail(s"не удалось создать приложение: ${error.describe.mkString("; ")}")

  /** Ответы на вопросы мастера создания профиля. */
  private def newProfileAnswers: List[String] =
    List(
      "office",
      "Офисный доступ",
      "auto",
      "1.1.1.1",
      "example.com",
      "https://example.com",
      "example.com"
    ) ++ List.fill(8)("")

  /** Запускает приложение на заданных командах и возвращает вывод. */
  private def runApp(lines: List[String], configBefore: AppConfig = config): (String, FakeCommandRunner, Path) =
    val directory = Files.createTempDirectory("netdiag-cli")
    val configPath = directory.resolve("config.json")
    saveConfig(configPath, configBefore)
    val runner = new FakeCommandRunner(CheckFixtures.responses())
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val input = new BufferedReader(new StringReader((lines :+ "exit").mkString("\n")))
    val app = openApp(configPath, runner, input, stream)
    app.run()
    stream.flush()
    (output.toString(StandardCharsets.UTF_8), runner, directory)
