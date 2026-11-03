package netdiag.cli

import netdiag.error.CommandError

enum Command:
  case Profiles

  case Diagnose(profileName: Option[String])

  case SelectProfile(profileName: String)

  case Ping(target: String)

  case Dns(name: String)

  case Http(url: String)

  case Trace(target: String)

  case Results

  case History

  case Compare(first: Int, second: Int)

  case Report

  case Reload

  case NewProfile

  case Help

  case Exit

  def label: String = this match
    case Profiles           => "profiles"
    case Diagnose(_)        => "diagnose"
    case SelectProfile(_)   => "use"
    case Ping(_)            => "ping"
    case Dns(_)             => "dns"
    case Http(_)            => "http"
    case Trace(_)           => "trace"
    case Results            => "results"
    case History            => "history"
    case Compare(_, _)      => "compare"
    case Report             => "report"
    case Reload             => "reload"
    case NewProfile         => "newprofile"
    case Help               => "help"
    case Exit               => "exit"

object CommandInterpreter:

  def parse(line: String): Either[CommandError, Option[Command]] =
    val text = line.trim
    if text.isEmpty then Right(None)
    else
      val parts = text.split("\\s+").toList
      val name = parts.head.toLowerCase
      val arguments = parts.tail

      name match
        case "profiles" | "profile"       => Right(Some(Command.Profiles))
        case "diagnose" | "diag"          => Right(Some(Command.Diagnose(argumentOption(arguments))))
        case "use" | "select"             => withArgument(name, arguments, text => Command.SelectProfile(text))
        case "ping"                       => withArgument(name, arguments, text => Command.Ping(text))
        case "dns"                        => withArgument(name, arguments, text => Command.Dns(text))
        case "http" | "https"             => withArgument(name, arguments, text => Command.Http(text))
        case "trace" | "tracert"          => withArgument(name, arguments, text => Command.Trace(text))
        case "results"                    => Right(Some(Command.Results))
        case "history"                    => Right(Some(Command.History))
        case "compare"                    => parseCompare(arguments)
        case "report"                     => Right(Some(Command.Report))
        case "reload"                     => Right(Some(Command.Reload))
        case "newprofile" | "new-profile" => Right(Some(Command.NewProfile))
        case "help" | "?"                 => Right(Some(Command.Help))
        case "exit" | "quit" | "q"        => Right(Some(Command.Exit))
        case _                            => Left(CommandError.UnknownCommand(parts.head))

  val helpLines: List[String] = List(
    "Команды приложения:",
    "  profiles              список профилей",
    "  use <профиль>         выбрать профиль для одиночных проверок",
    "  diagnose [профиль]    полная диагностика",
    "  ping <адрес|gateway>  проверка доступности узла",
    "  dns <имя>             проверка разрешения имени",
    "  http <адрес>          проверка веб-ресурса",
    "  trace <узел>          трассировка маршрута",
    "  results               результаты последнего запуска",
    "  history               сохранённые запуски",
    "  compare <номер> <номер>  сравнение двух запусков",
    "  report                текстовый отчёт по последнему запуску",
    "  reload                перечитать конфигурационный файл",
    "  newprofile            создать новый профиль",
    "  help                  эта справка",
    "  exit                  завершение работы"
  )

  private def argumentOption(arguments: List[String]): Option[String] =
    if arguments.isEmpty then None else Some(arguments.head)

  private def withArgument(
      name: String,
      arguments: List[String],
      make: String => Command
  ): Either[CommandError, Option[Command]] =
    arguments match
      case value :: _ => Right(Some(make(value)))
      case Nil        => Left(CommandError.MissingArgument(name))

  private def parseCompare(arguments: List[String]): Either[CommandError, Option[Command]] =
    arguments match
      case first :: second :: _ =>
        first.toIntOption match
          case None => Left(CommandError.NotANumber(first))
          case Some(left) =>
            second.toIntOption match
              case None       => Left(CommandError.NotANumber(second))
              case Some(right) => Right(Some(Command.Compare(left, right)))
      case _ => Left(CommandError.CompareNeedsTwoNumbers)
