package netdiag.cli

import netdiag.cli.CommandInterpreter.helpLines
import netdiag.error.CommandError
import munit.FunSuite

/** Проверка разбора команд, введённых пользователем. */
class CommandInterpreterSuite extends FunSuite:

  test("пустая строка не считается командой"):
    assertEquals(CommandInterpreter.parse(""), Right(None))
    assertEquals(CommandInterpreter.parse("   "), Right(None))

  test("команды без параметров разбираются без параметров"):
    assertEquals(CommandInterpreter.parse("profiles"), Right(Some(Command.Profiles)))
    assertEquals(CommandInterpreter.parse("RESULTS"), Right(Some(Command.Results)))
    assertEquals(CommandInterpreter.parse("history"), Right(Some(Command.History)))
    assertEquals(CommandInterpreter.parse("report"), Right(Some(Command.Report)))
    assertEquals(CommandInterpreter.parse("reload"), Right(Some(Command.Reload)))
    assertEquals(CommandInterpreter.parse("newprofile"), Right(Some(Command.NewProfile)))
    assertEquals(CommandInterpreter.parse("help"), Right(Some(Command.Help)))
    assertEquals(CommandInterpreter.parse("exit"), Right(Some(Command.Exit)))

  test("диагностика работает без имени профиля и с ним"):
    assertEquals(CommandInterpreter.parse("diagnose"), Right(Some(Command.Diagnose(None))))
    assertEquals(CommandInterpreter.parse("diagnose home"), Right(Some(Command.Diagnose(Some("home")))))

  test("одиночные проверки требуют параметр"):
    assertEquals(CommandInterpreter.parse("ping 1.1.1.1"), Right(Some(Command.Ping("1.1.1.1"))))
    assertEquals(CommandInterpreter.parse("ping gateway"), Right(Some(Command.Ping("gateway"))))
    assertEquals(CommandInterpreter.parse("dns example.com"), Right(Some(Command.Dns("example.com"))))
    assertEquals(CommandInterpreter.parse("http https://example.com"), Right(Some(Command.Http("https://example.com"))))
    assertEquals(CommandInterpreter.parse("tracert example.com"), Right(Some(Command.Trace("example.com"))))
    assertEquals(CommandInterpreter.parse("use home"), Right(Some(Command.SelectProfile("home"))))

  test("неизвестная команда представлена отдельным вариантом ошибки"):
    assertEquals(CommandInterpreter.parse("абракадабра"), Left(CommandError.UnknownCommand("абракадабра")))
    assert(CommandError.UnknownCommand("абракадабра").describe.head.contains("неизвестная команда"))

  test("команда без обязательного параметра объясняет ошибку"):
    assertEquals(CommandInterpreter.parse("ping"), Left(CommandError.MissingArgument("ping")))
    assert(CommandError.MissingArgument("ping").describe.head.contains("не хватает параметра"))

  test("сравнение требует два номера запуска"):
    assertEquals(CommandInterpreter.parse("compare 3 4"), Right(Some(Command.Compare(3, 4))))
    assertEquals(CommandInterpreter.parse("compare 3"), Left(CommandError.CompareNeedsTwoNumbers))
    assertEquals(CommandInterpreter.parse("compare один два"), Left(CommandError.NotANumber("один")))
    assert(CommandError.CompareNeedsTwoNumbers.describe.head.contains("два номера запуска"))
    assert(CommandError.NotANumber("один").describe.head.contains("должны быть числами"))

  test("разные причины ошибок различаются"):
    assert(CommandInterpreter.parse("абракадабра") != CommandInterpreter.parse("ping"))

  test("лишние пробелы не мешают разбору"):
    assertEquals(CommandInterpreter.parse("  dns    example.com  "), Right(Some(Command.Dns("example.com"))))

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
