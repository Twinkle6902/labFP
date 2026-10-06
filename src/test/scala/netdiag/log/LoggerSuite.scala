package netdiag.log

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class LoggerSuite extends munit.FunSuite:

  private def withTempFile(test: Path => Unit): Unit =
    val directory = Files.createTempDirectory("netdiag-log")
    val file = directory.resolve("diagnostic.log")
    try test(file)
    finally
      Files.deleteIfExists(file)
      Files.deleteIfExists(directory)

  private def readLines(file: Path): List[String] =
    String(Files.readAllBytes(file), StandardCharsets.UTF_8).linesIterator.toList

  test("запись попадает в файл") {
    withTempFile { file =>
      val logger = Logger.create(file)
      logger.info("Приложение запущено")
      logger.warn("Обнаружены потери пакетов")
      logger.close()
      val lines = readLines(file)
      assertEquals(lines.size, 2)
      assert(lines(0).contains("Приложение запущено"), "ожидалось сообщение в журнале")
      assert(lines(0).contains("INFO"), "ожидался уровень INFO")
      assert(lines(1).contains("WARN"), "ожидался уровень WARN")
    }
  }

  test("журнал дописывается, а не перезаписывается") {
    withTempFile { file =>
      val first = Logger.create(file)
      first.info("первый запуск")
      first.close()
      val second = Logger.create(file)
      second.info("второй запуск")
      second.close()
      assertEquals(readLines(file).size, 2)
    }
  }

  test("формат строки: дата, время, уровень, сообщение") {
    withTempFile { file =>
      val logger = Logger.create(file)
      logger.info("проверка")
      logger.close()
      val line = readLines(file)(0)
      assert(line.matches("""\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2} INFO   проверка"""),
        s"неожиданный формат строки: '$line'")
    }
  }

  test("пароли и ключи не попадают в журнал") {
    val text = "Строка подключения: SSID=Home password=secret123"
    val clean = LogSanitizer.sanitize(text)
    assert(!clean.contains("secret123"), "пароль не должен попадать в журнал")
    assert(clean.contains("скрыто"), "вместо сообщения должна быть заглушка")
  }

  test("данные авторизации в адресе скрываются") {
    val clean = LogSanitizer.sanitize("Запрос https://user:pass@example.com/page")
    assert(!clean.contains("pass@"), "пароль из адреса не должен попадать в журнал")
    assert(clean.contains("***@example.com"), "ожидалась маска учётных данных")
  }

  test("обычные сообщения не изменяются") {
    val text = "Проверка завершена: type=gateway, result=success"
    assertEquals(LogSanitizer.sanitize(text), text)
  }

  test("слишком длинное сообщение обрезается") {
    val long = "a" * 5000
    val clean = LogSanitizer.sanitize(long)
    assert(clean.length < 2000, "сообщение должно быть обрезано")
    assert(clean.contains("обрезано"), "ожидалась отметка об обрезке")
  }

  test("журнал, который ничего не пишет, не падает") {
    val logger = Logger.disabled
    logger.info("сообщение")
    logger.warn("сообщение")
    logger.error("сообщение")
    assert(!logger.isEnabled, "отключённый журнал не должен быть включён")
  }
