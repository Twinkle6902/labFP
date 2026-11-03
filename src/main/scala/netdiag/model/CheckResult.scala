package netdiag.model

import java.time.Instant

enum CheckType:
  case Interface
  case GatewayPing
  case ExternalPing
  case Dns
  case Http
  case Trace

  def label: String = this match
    case Interface    => "interface"
    case GatewayPing  => "gateway"
    case ExternalPing => "external"
    case Dns          => "dns"
    case Http         => "http"
    case Trace        => "trace"

enum CheckStatus:
  case Success

  case Warning

  case Failed

  case Unavailable

  def label: String = this match
    case Success     => "success"
    case Warning     => "warning"
    case Failed      => "failed"
    case Unavailable => "unavailable"

sealed trait CheckResult:
  def checkType: CheckType
  def target: String
  def tool: String
  def startedAt: Instant
  def finishedAt: Instant
  def exitCode: Option[Int]
  def status: CheckStatus
  def warnings: List[String]
  def complete: Boolean
  def rawOutput: String

  def describe: List[String]

  def durationMs: Long = finishedAt.toEpochMilli - startedAt.toEpochMilli

  def typeLabel: String = checkType.label
  def statusLabel: String = status.label

case class InterfaceInfo(
    name: String,
    description: String,
    active: Boolean,
    ipv4Addresses: List[String],
    gateway: Option[String],
    dnsServers: List[String]
)

case class InterfaceResult(
    tool: String,
    startedAt: Instant,
    finishedAt: Instant,
    exitCode: Option[Int],
    status: CheckStatus,
    interfaces: List[InterfaceInfo],
    gateway: Option[String],
    defaultRoutePresent: Boolean,
    warnings: List[String],
    complete: Boolean,
    rawOutput: String
) extends CheckResult:

  val checkType: CheckType = CheckType.Interface
  val target: String = "локальные интерфейсы"

  def activeWithAddress: List[InterfaceInfo] =
    interfaces.filter(info => info.active && info.ipv4Addresses.nonEmpty)

  def describe: List[String] =
    val head = List(
      s"Интерфейсов найдено: ${interfaces.size}",
      s"Активных с IP-адресом: ${activeWithAddress.size}",
      s"Маршрут по умолчанию: ${if defaultRoutePresent then "есть" else "нет"}"
    )
    val rows = interfaces.map { info =>
      val addresses = if info.ipv4Addresses.isEmpty then "нет" else info.ipv4Addresses.mkString(", ")
      val gateway = info.gateway.getOrElse("нет")
      val state = if info.active then "активен" else "неактивен"
      s"  - ${info.name} [$state] адреса: $addresses, шлюз: $gateway"
    }
    head ++ rows

case class PingResult(
    kind: CheckType,
    target: String,
    tool: String,
    startedAt: Instant,
    finishedAt: Instant,
    exitCode: Option[Int],
    status: CheckStatus,
    sent: Int,
    received: Int,
    lossPercent: Double,
    minMs: Option[Long],
    avgMs: Option[Long],
    maxMs: Option[Long],
    timeoutsInRow: Int,
    jitterMs: Option[Long],
    warnings: List[String],
    complete: Boolean,
    rawOutput: String
) extends CheckResult:

  val checkType: CheckType = kind

  def answered: Boolean = received > 0

  private val jitterWarningMilliseconds = 50L

  def unstable: Boolean =
    lossPercent > 0.0 || timeoutsInRow >= 2 || jitterMs.exists(value => value >= jitterWarningMilliseconds)

  private def formatMs(value: Option[Long]): String =
    value match
      case Some(number) => s"$number мс"
      case None         => "нет данных"

  def describe: List[String] =
    val head = List(
      s"Отправлено пакетов: $sent",
      s"Получено ответов: $received",
      f"Потеряно: $lossPercent%.0f %%",
      "",
      s"Минимальная задержка: ${formatMs(minMs)}",
      s"Средняя задержка: ${formatMs(avgMs)}",
      s"Максимальная задержка: ${formatMs(maxMs)}"
    )
    val tail =
      if timeoutsInRow > 0 then List(s"Максимальная последовательность пропусков: $timeoutsInRow")
      else List.empty
    head ++ tail ++ assessment

  private def assessment: List[String] =
    if status == CheckStatus.Success || status == CheckStatus.Unavailable || !answered then List.empty
    else
      val reasons = List(
        Option.when(lossPercent > 0.0)(f"обнаружены потери пакетов: $lossPercent%.0f %%"),
        Option.when(timeoutsInRow >= 2)(s"пропуски пакетов подряд: $timeoutsInRow"),
        Option.when(jitterMs.exists(value => value >= jitterWarningMilliseconds)) {
          val spread = (minMs, maxMs) match
            case (Some(minimum), Some(maximum)) => s" (от $minimum до $maximum мс)"
            case _                              => ""
          s"резкие скачки задержки$spread"
        }
      ).flatten
      val description = reasons match
        case Nil => List(s"средняя или максимальная задержка выше допустимой (${formatMs(avgMs)})")
        case _   => reasons
      List(
        "",
        s"Состояние: ${if unstable then "нестабильное соединение" else "задержка выше нормы"}",
        s"Причина: ${description.mkString(", ")}."
      )

case class DnsResult(
    target: String,
    tool: String,
    startedAt: Instant,
    finishedAt: Instant,
    exitCode: Option[Int],
    status: CheckStatus,
    resolved: Boolean,
    addresses: List[String],
    server: Option[String],
    timedOut: Boolean,
    repeatedMatches: Option[Boolean],
    warnings: List[String],
    complete: Boolean,
    rawOutput: String
) extends CheckResult:

  val checkType: CheckType = CheckType.Dns

  def describe: List[String] =
    val head = List(
      s"Состояние: ${if resolved then "успешно" else "не разрешено"}",
      s"Полученные адреса: ${if addresses.isEmpty then "нет" else addresses.mkString(", ")}",
      s"DNS-сервер: ${server.getOrElse("не определён")}",
      s"Время выполнения: $durationMs мс",
      s"Превышение времени ожидания: ${if timedOut then "да" else "нет"}"
    )
    val repeat = repeatedMatches match
      case Some(true)  => List("Повторный запрос: результаты совпадают")
      case Some(false) => List("Повторный запрос: результаты различаются")
      case None        => List("Повторный запрос: не выполнялся")
    head ++ repeat

case class HttpResult(
    target: String,
    tool: String,
    startedAt: Instant,
    finishedAt: Instant,
    exitCode: Option[Int],
    status: CheckStatus,
    connected: Boolean,
    gotResponse: Boolean,
    code: Option[Int],
    finalUrl: Option[String],
    redirects: Int,
    elapsedMs: Long,
    tlsError: Boolean,
    timedOut: Boolean,
    errorMessage: Option[String],
    warnings: List[String],
    complete: Boolean,
    rawOutput: String
) extends CheckResult:

  val checkType: CheckType = CheckType.Http

  private def formatCode: String =
    code match
      case Some(number) => number.toString
      case None         => "нет ответа"

  def describe: List[String] =
    val head = List(
      s"Состояние: ${if gotResponse then "получен ответ" else "нет ответа"}",
      s"Соединение установлено: ${if connected then "да" else "нет"}",
      s"Код ответа: $formatCode",
      s"Итоговый адрес: ${finalUrl.getOrElse("нет")}",
      s"Время: $elapsedMs мс",
      s"Перенаправлений: $redirects",
      s"Ошибка TLS: ${if tlsError then "да" else "нет"}",
      s"Превышение времени ожидания: ${if timedOut then "да" else "нет"}"
    )
    val error = errorMessage match
      case Some(message) => List(s"Сообщение утилиты: $message")
      case None          => List.empty
    head ++ error

case class TraceHop(
    index: Int,
    address: Option[String],
    timesMs: List[Long]
):
  def answered: Boolean = address.isDefined

  def format: String =
    val node = address.getOrElse("*")
    val times = if timesMs.isEmpty then "нет ответа" else timesMs.mkString(" мс, ") + " мс"
    s"$index   $node   $times"

case class TraceResult(
    target: String,
    tool: String,
    startedAt: Instant,
    finishedAt: Instant,
    exitCode: Option[Int],
    status: CheckStatus,
    hops: List[TraceHop],
    reachedTarget: Boolean,
    warnings: List[String],
    complete: Boolean,
    rawOutput: String
) extends CheckResult:

  val checkType: CheckType = CheckType.Trace

  def silentHops: List[Int] =
    hops.collect { case hop if hop.address.isEmpty => hop.index }

  def describe: List[String] =
    val rows = hops.map(hop => s"  ${hop.format}")
    val head = List(s"Маршрут до $target:", "")
    val tail = List(
      "",
      s"Переходов: ${hops.size}",
      s"Цель достигнута: ${if reachedTarget then "да" else "нет"}",
      s"Переходы без ответа: ${if silentHops.isEmpty then "нет" else silentHops.mkString(", ")}"
    )
    head ++ rows ++ tail
