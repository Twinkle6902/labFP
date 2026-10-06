package netdiag.cli

import netdiag.cli.CommandInterpreter.helpLines
import munit.FunSuite

/** Проверка разбора команд, введённых пользователем. */
class CommandInterpreterSuite extends FunSuite:

  test("пустая строка не считается командой"):
    assertEquals(CommandInterpreter.parse(""), Command.Empty)
    assertEquals(CommandInterpreter.parse("   "), Command.Empty)

  test("команды без параметров разбираются без параметров"):
    assertEquals(CommandInterpreter.parse("profiles"), Command.Profiles)
    assertEquals(CommandInterpreter.parse("RESULTS"), Command.Results)
    assertEquals(CommandInterpreter.parse("history"), Command.History)
    assertEquals(CommandInterpreter.parse("report"), Command.Report)
    assertEquals(CommandInterpreter.parse("reload"), Command.Reload)
    assertEquals(CommandInterpreter.parse("newprofile"), Command.NewProfile)
    assertEquals(CommandInterpreter.parse("help"), Command.Help)
    assertEquals(CommandInterpreter.parse("exit"), Command.Exit)

  test("диагностика работает без имени профиля и с ним"):
    assertEquals(CommandInterpreter.parse("diagnose"), Command.Diagnose(None))
    assertEquals(CommandInterpreter.parse("diagnose home"), Command.Diagnose(Some("home")))

  test("одиночные проверки требуют параметр"):
    assertEquals(CommandInterpreter.parse("ping 1.1.1.1"), Command.Ping("1.1.1.1"))
    assertEquals(CommandInterpreter.parse("ping gateway"), Command.Ping("gateway"))
    assertEquals(CommandInterpreter.parse("dns example.com"), Command.Dns("example.com"))
    assertEquals(CommandInterpreter.parse("http https://example.com"), Command.Http("https://example.com"))
    assertEquals(CommandInterpreter.parse("tracert example.com"), Command.Trace("example.com"))
    assertEquals(CommandInterpreter.parse("use home"), Command.SelectProfile("home"))

  test("неизвестная команда объясняет ошибку"):
    CommandInterpreter.parse("абракадабра") match
      case Command.Error(message) => assert(message.contains("неизвестная команда"))
      case other                   => fail(s"ожидалась ошибка, получено: $other")

  test("команда без обязательного параметра объясняет ошибку"):
    CommandInterpreter.parse("ping") match
      case Command.Error(message) => assert(message.contains("не хватает параметра"))
      case other                   => fail(s"ожидалась ошибка, получено: $other")

  test("сравнение требует два номера запуска"):
    assertEquals(CommandInterpreter.parse("compare 3 4"), Command.Compare(3, 4))
    CommandInterpreter.parse("compare 3") match
      case Command.Error(message) => assert(message.contains("два номера запуска"))
      case other                   => fail(s"ожидалась ошибка, получено: $other")
    CommandInterpreter.parse("compare один два") match
      case Command.Error(message) => assert(message.contains("должны быть числами"))
      case other                   => fail(s"ожидалась ошибка, получено: $other")

  test("лишние пробелы не мешают разбору"):
    assertEquals(CommandInterpreter.parse("  dns    example.com  "), Command.Dns("example.com"))

  test("справка перечисляет основные команды"):
    val text = helpLines.mkString("\n")
    assert(text.contains("diagnose"))
    assert(text.contains("compare"))
    assert(text.contains("newprofile"))
    assert(text.contains("exit"))

  test("для журнала доступно имя команды без пользовательского ввода"):
    assertEquals(Command.Ping("секретный-узел").label, "ping")
    assertEquals(Command.Diagnose(Some("профиль")).label, "diagnose")
    assertEquals(Command.SelectProfile("профиль").label, "use")
    assertEquals(Command.Compare(1, 2).label, "compare")
    assertEquals(Command.Empty.label, "empty")
    CommandInterpreter.parse("абракадабра").label match
      case value => assert(value.startsWith("ошибка"))
