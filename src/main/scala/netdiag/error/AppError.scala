package netdiag.error

import java.nio.file.Path

// ошибки команд
sealed trait AppError:

  def describe: List[String]

enum CommandError extends AppError:

  case UnknownCommand(text: String)

  case MissingArgument(command: String)

  case CompareNeedsTwoNumbers

  case NotANumber(value: String)

  def describe: List[String] = this match
    case UnknownCommand(text)     => List(s"неизвестная команда: $text")
    case MissingArgument(command) => List(s"команде $command не хватает параметра")
    case CompareNeedsTwoNumbers   => List("команде compare нужны два номера запуска, например: compare 12 15")
    case NotANumber(value)        => List(s"номера запусков должны быть числами: $value")

// ошибки конфигурации
sealed trait ValidationIssue:

  def describe: String

  def isWarning: Boolean = false

enum ConfigIssue extends ValidationIssue:

  case EmptyLogFile
  case EmptyHistoryFile
  case EmptyReportDirectory
  case NoProfiles
  case EmptyDefaultProfile
  case DefaultProfileMissing(name: String)

  def describe: String = this match
    case EmptyLogFile               => "не указан путь к файлу журнала (logFile)"
    case EmptyHistoryFile           => "не указан путь к файлу истории (historyFile)"
    case EmptyReportDirectory       => "не указан каталог для отчётов (reportDirectory)"
    case NoProfiles                 => "не задано ни одного профиля"
    case EmptyDefaultProfile        => "не указан профиль по умолчанию (defaultProfile)"
    case DefaultProfileMissing(name) => s"профиль по умолчанию '$name' не существует"

// ошибки профиля
enum ProfileProblem:

  case EmptyName
  case NoExternalTargets
  case BadExternalTarget(value: String)
  case BadGateway(value: String)
  case BadHttpUrl(value: String)
  case PingCountTooSmall
  case TimeoutTooSmall
  case HopsTooSmall
  case WarningLatencyAboveCritical
  case WarningLossAboveCritical
  case WarningLossOutOfRange
  case CriticalLossOutOfRange
  case NegativeLatency
  case NegativeHttpTime
  case DnsNamesMissing
  case HttpTargetsMissing
  case TraceTargetMissing

  def describe: String = this match
    case EmptyName                   => "имя профиля не указано"
    case NoExternalTargets           => "не задано ни одной внешней цели (externalIpTargets)"
    case BadExternalTarget(value)    => s"внешний адрес '$value' записан в неправильном формате"
    case BadGateway(value)           => s"адрес шлюза '$value' записан в неправильном формате"
    case BadHttpUrl(value)           => s"HTTP-адрес '$value' записан в неправильном формате"
    case PingCountTooSmall           => "количество пакетов меньше единицы (pingCount)"
    case TimeoutTooSmall             => "время ожидания меньше единицы (timeoutMilliseconds)"
    case HopsTooSmall                => "максимальное количество переходов меньше единицы (maximumRouteHops)"
    case WarningLatencyAboveCritical => "порог предупреждения по задержке больше критического"
    case WarningLossAboveCritical    => "порог предупреждения по потерям больше критического"
    case WarningLossOutOfRange       => "порог потерь вне диапазона от 0 до 100"
    case CriticalLossOutOfRange      => "критический порог потерь вне диапазона от 0 до 100"
    case NegativeLatency             => "порог задержки не может быть отрицательным"
    case NegativeHttpTime            => "порог времени HTTP-запроса не может быть отрицательным"
    case DnsNamesMissing             => "не заданы доменные имена, проверка DNS будет пропущена"
    case HttpTargetsMissing          => "не заданы веб-ресурсы, проверка HTTP будет пропущена"
    case TraceTargetMissing          => "не задан узел трассировки, проверка маршрута будет пропущена"

  def isWarning: Boolean = this match
    case DnsNamesMissing | HttpTargetsMissing | TraceTargetMissing => true
    case _                                                          => false

// ошибка конкретного профиля
case class ProfileIssue(profile: String, problem: ProfileProblem) extends ValidationIssue:

  def describe: String =
    problem match
      case ProfileProblem.EmptyName => problem.describe
      case _                        => s"профиль '$profile': ${problem.describe}"

  override def isWarning: Boolean = problem.isWarning

// ошибки загрузки
enum ConfigError extends AppError:

  case FileMissing(path: Path)
  case ReadFailed(path: Path)
  case WriteFailed(path: Path)
  case ParseFailed
  case NotAnObject(what: String)
  case TemplateMissing
  case InvalidConfig(issues: List[ValidationIssue])

  def describe: List[String] = this match
    case FileMissing(path)     => List(s"файл конфигурации не найден: $path")
    case ReadFailed(path)      => List(s"не удалось прочитать файл конфигурации: $path")
    case WriteFailed(path)     => List(s"не удалось сохранить конфигурацию: $path")
    case ParseFailed           => List("не удалось разобрать конфигурацию: некорректный JSON")
    case NotAnObject(what)     => List(s"$what должен быть объектом JSON")
    case TemplateMissing       => List("не найден встроенный шаблон конфигурации default-config.json")
    case InvalidConfig(issues) => issues.map(_.describe)

// ошибки создания профиля
enum ProfileError extends AppError:

  case Cancelled
  case InvalidName(name: String)
  case InvalidProfile(issues: List[ValidationIssue])

  def describe: List[String] = this match
    case Cancelled            => List("профиль не создан")
    case InvalidName(name)    => List(s"имя профиля '$name' содержит недопустимые символы")
    case InvalidProfile(issues) => issues.map(_.describe)

// ошибки чтения и запуска истории
enum HistoryError extends AppError:

  case ReadFailed(path: Path)
  case WriteFailed(path: Path)
  case Corrupted
  case SessionMissing(id: Int, available: List[Int])

  def describe: List[String] = this match
    case ReadFailed(path)  => List(s"не удалось прочитать историю: $path")
    case WriteFailed(path) => List(s"не удалось сохранить историю: $path")
    case Corrupted         => List("история повреждена: некорректный JSON")
    case SessionMissing(id, available) =>
      List(
        s"В истории нет указанных запусков: №$id. " +
          s"Доступны: ${available.map(number => s"№$number").mkString(", ")}"
      )

// ошибки парсеров
enum ParseError extends AppError:

  case EmptyOutput(tool: String)

  case UnrecognizedFormat(tool: String)

  def describe: List[String] = this match
    case EmptyOutput(tool)        => List(s"вывод $tool пуст")
    case UnrecognizedFormat(tool) => List(s"формат вывода $tool не распознан")

enum ReportError extends AppError:

  case WriteFailed(path: Path)

  def describe: List[String] = this match
    case WriteFailed(path) => List(s"не удалось сохранить отчёт: $path")
