package netdiag.cli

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

  case Empty

  case Error(message: String)

  //имя команды для журнала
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
    case Empty              => "empty"
    case Error(message)     => s"ошибка ($message)"

object CommandInterpreter:

  def parse(line: String): Command =
    val text = line.trim
    if text.isEmpty then Command.Empty
    else
      val parts = text.split("\\s+").toList
      val name = parts.head.toLowerCase
      val arguments = parts.tail

      name match
        case "profiles" | "profile"      => Command.Profiles
        case "diagnose" | "diag"         => Command.Diagnose(argumentOption(arguments))
        case "use" | "select"            => withArgument(name, arguments, text => Command.SelectProfile(text))
        case "ping"                      => withArgument(name, arguments, text => Command.Ping(text))
        case "dns"                       => withArgument(name, arguments, text => Command.Dns(text))
        case "http" | "https"            => withArgument(name, arguments, text => Command.Http(text))
        case "trace" | "tracert"         => withArgument(name, arguments, text => Command.Trace(text))
        case "results"                   => Command.Results
        case "history"                   => Command.History
        case "compare"                   => parseCompare(arguments)
        case "report"                    => Command.Report
        case "reload"                    => Command.Reload
        case "newprofile" | "new-profile" => Command.NewProfile
        case "help" | "?"                => Command.Help
        case "exit" | "quit" | "q"       => Command.Exit
        case _                            => Command.Error(s"неизвестная команда: ${parts.head}")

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

  private def withArgument(name: String, arguments: List[String], make: String => Command): Command =
    if arguments.isEmpty then Command.Error(s"команде $name не хватает параметра")
    else make(arguments.head)

  private def parseCompare(arguments: List[String]): Command =
    if arguments.size < 2 then Command.Error("команде compare нужны два номера запуска, например: compare 12 15")
    else
      val first = arguments(0).toIntOption
      val second = arguments(1).toIntOption
      if first.isEmpty || second.isEmpty then Command.Error("номера запусков должны быть числами")
      else Command.Compare(first.get, second.get)
