package netdiag.process

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import netdiag.log.Logger

class CommandRunnerSuite extends munit.FunSuite:

  private val logger = Logger.disabled

  test("успешный запуск возвращает код 0 и вывод") {
    val runner = new SystemCommandRunner(logger)
    val result = runner.run("ping", List("-n", "1", "127.0.0.1"), 5000)
    assert(result.isSuccess, "ожидался успешный запуск")
    assertEquals(result.exitCode, Some(0))
    assert(result.stdout.nonEmpty, "ожидался непустой вывод")
  }

  test("время ожидания ограничивает выполнение") {
    val runner = new SystemCommandRunner(logger)
    val result = runner.run("ping", List("-n", "20", "10.255.255.255"), 1000)
    assert(result.timedOut, "ожидалось превышение времени ожидания")
    assert(!result.isSuccess, "прерванная команда не считается успешной")
  }

  test("ненулевой код завершения не считается успехом") {
    val runner = new SystemCommandRunner(logger)
    val result = runner.run("ping", List("-n", "1", "999.1.1.1"), 5000)
    assert(!result.exitCode.contains(0), "ожидался ненулевой код завершения")
    assert(!result.isSuccess, "ненулевой код завершения — это не успех")
  }

  test("отсутствующая программа не приводит к аварии") {
    val runner = new SystemCommandRunner(logger)
    val result = runner.run("netdiag-no-such-tool", List(), 2000)
    assert(result.startError.isDefined, "ожидалась ошибка запуска")
    assert(!result.isSuccess, "запуск несуществующей программы не успешен")
  }

  test("команда и её аргументы сохраняются для журнала") {
    val runner = new SystemCommandRunner(logger)
    val result = runner.run("ping", List("-n", "4", "1.1.1.1"), 1000)
    assertEquals(result.commandLine, "ping -n 4 1.1.1.1")
  }

  test("вывод разбивается на непустые строки") {
    val runner = new SystemCommandRunner(logger)
    val result = runner.run("ping", List("-n", "1", "127.0.0.1"), 5000)
    val lines = result.outputLines
    assert(lines.nonEmpty, "ожидались строки вывода")
    for line <- lines do
      assert(line.trim.nonEmpty, "пустые строки не должны попадать в список")
  }

  test("кодировка вывода определяется автоматически") {
    val cyrillic = "Проверка узла"
    val utf8 = cyrillic.getBytes(StandardCharsets.UTF_8)
    assertEquals(OutputDecoder.decode(utf8), cyrillic)
  }

  test("вывод без русских букв читается без потерь") {
    val text = "Reply from 127.0.0.1: bytes=32 time=1ms TTL=127"
    assertEquals(OutputDecoder.decode(text.getBytes(StandardCharsets.UTF_8)), text)
  }

  test("кодовая страница 866 определяется как IBM866") {
    val charset = OutputDecoder.charsetByCodePage(866)
    assertEquals(charset.map(_.name), Some("IBM866"))
  }

  test("кодовая страница 1251 определяется как windows-1251") {
    val charset = OutputDecoder.charsetByCodePage(1251)
    assertEquals(charset.map(_.name), Some("windows-1251"))
  }

  test("неизвестная кодовая страница не приводит к ошибке") {
    assertEquals(OutputDecoder.charsetByCodePage(437), None)
  }

  test("вывод в кодовой странице 866 читается правильно") {
    val text = "Адаптер Ethernet Ethernet:\r\n   Основной шлюз. . . . . . : 192.168.3.1"
    val bytes = text.getBytes(OutputDecoder.charsetByCodePage(866).get)
    assertEquals(OutputDecoder.decode(bytes), text)
  }

  test("вывод в кодовой странице 1251 читается правильно") {
    val text = "Имя:     example.com"
    val bytes = text.getBytes(OutputDecoder.charsetByCodePage(1251).get)
    assertEquals(OutputDecoder.decode(bytes), text)
  }

  test("кодировка консоли используется при разборе вывода") {
    val text = "Адаптер Ethernet Ethernet:"
    val console = OutputDecoder.charsetByCodePage(866).get
    assertEquals(OutputDecoder.decode(text.getBytes(console), Some(console)), text)
  }

  test("пустой вывод разбирается без ошибок") {
    assertEquals(OutputDecoder.decode(Array.emptyByteArray), "")
  }

class ToolLocatorSuite extends munit.FunSuite:

  test("существующая утилита находится в PATH") {
    val report = ToolLocator.check(List("ping"))
    assert(report.isAvailable("ping"), "ping должен быть найден в PATH")
    assertEquals(report.missingNames, List.empty)
  }

  test("отсутствующая утилита не считается доступной") {
    val report = ToolLocator.check(List("netdiag-no-such-tool"))
    assert(!report.isAvailable("netdiag-no-such-tool"), "несуществующей утилиты быть не должно")
    assertEquals(report.missingNames, List("netdiag-no-such-tool"))
  }

  test("отчёт содержит строки вида [+] и [-]") {
    val report = ToolLocator.check(List("ping", "netdiag-no-such-tool"))
    val lines = report.describe
    assertEquals(lines.size, 2)
    assert(lines(0).startsWith("[+] ping"), s"ожидалась отметка о наличии: ${lines(0)}")
    assert(lines(1).startsWith("[-] netdiag-no-such-tool"), s"ожидалась отметка об отсутствии: ${lines(1)}")
  }

  test("сводка содержит количество найденных и отсутствующих утилит") {
    val report = ToolLocator.check(List("ping", "netdiag-no-such-tool"))
    assertEquals(report.summary, "available=1, missing=1")
  }

  test("при отсутствии утилит объясняется, что произойдёт") {
    val report = ToolLocator.check(List("netdiag-no-such-tool"))
    val message = report.unavailableMessage.mkString(" ")
    assert(message.contains("netdiag-no-such-tool"), "ожидалось имя отсутствующей утилиты")
    assert(message.contains("продолжат"), "ожидалось сообщение о продолжении диагностики")
  }

  test("поиск в пустом списке каталогов ничего не находит") {
    val empty: List[Path] = List.empty
    assertEquals(ToolLocator.findExecutable("ping", empty), None)
  }

  test("утилита находится в конкретном каталоге") {
    val directory = Files.createTempDirectory("netdiag-tools")
    val file = directory.resolve("fake-tool.exe")
    try
      Files.write(file, "not really an executable".getBytes(StandardCharsets.UTF_8))
      val found = ToolLocator.findExecutable("fake-tool", List(directory))
      assert(found.isDefined, "ожидалось, что файл будет найден в указанном каталоге")
    finally
      Files.deleteIfExists(file)
      Files.deleteIfExists(directory)
  }
