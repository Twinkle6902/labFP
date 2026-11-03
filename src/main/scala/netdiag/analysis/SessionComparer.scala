package netdiag.analysis

import netdiag.model.DiagnosticSession

//сравнение диагностик
case class Comparison(lines: List[String], changes: List[String]):

  def changed: Boolean = changes.nonEmpty

  def describe: List[String] =
    val head = lines ++ List("", "Изменение:")
    val body =
      if changes.isEmpty then List("  - существенных изменений не обнаружено")
      else changes.map(line => s"  - $line")
    head ++ body

object SessionComparer:

  private case class Row(label: String, first: String, second: String)
  
  //потери пакетов
  private val lossDifference = 5.0

  //заметная задержка
  private val latencyShare = 1.2
  private val latencyDifferenceMs = 10L

  def compare(first: DiagnosticSession, second: DiagnosticSession): Comparison =
    val rows = List(
      Row("Потери до шлюза", percentText(gatewayLoss(first)), percentText(gatewayLoss(second))),
      Row("Потери до внешнего узла", percentText(externalLoss(first)), percentText(externalLoss(second))),
      Row("Средняя задержка", millisText(externalLatency(first)), millisText(externalLatency(second))),
      Row("DNS", dnsState(first), dnsState(second)),
      Row("HTTP", httpState(first), httpState(second)),
      Row("Количество переходов", hopsText(first), hopsText(second)),
      Row("Заключение", first.conclusion.title, second.conclusion.title)
    )
    Comparison(render(first, second, rows), changes(first, second))


  private def render(first: DiagnosticSession, second: DiagnosticSession, rows: List[Row]): List[String] =
    val firstHeader = s"Диагностика ${first.id}"
    val secondHeader = s"Диагностика ${second.id}"
    val labelWidth = longestWidth(rows.map(row => row.label)) + 2
    val firstWidth = longestWidth(firstHeader :: rows.map(row => row.first)) + 4

    def format(label: String, value1: String, value2: String): String =
      label.padTo(labelWidth, ' ') + value1.padTo(firstWidth, ' ') + value2

    val header = List(
      s"Сравнение диагностик ${first.id} и ${second.id}:",
      "",
      format("", firstHeader, secondHeader)
    )
    val body = rows.map(row => format(row.label, row.first, row.second))
    header ++ body

  private def longestWidth(values: List[String]): Int =
    var width = 0
    for value <- values do
      if value.length > width then width = value.length
    width

  //показатели запуска
  private def gatewayLoss(session: DiagnosticSession): Option[Double] =
    worstLoss(session.gatewayPings)

  private def externalLoss(session: DiagnosticSession): Option[Double] =
    worstLoss(session.externalPings)

  private def worstLoss(pings: List[netdiag.model.PingResult]): Option[Double] =
    pings.map(ping => ping.lossPercent).maxOption

  //наибольшая задержка до внешних узлов
  private def externalLatency(session: DiagnosticSession): Option[Long] =
    session.externalPings.flatMap(ping => ping.avgMs).maxOption

  private def dnsState(session: DiagnosticSession): String =
    if session.dnsResults.isEmpty then "не проверялось"
    else if session.dnsResults.forall(result => result.resolved) then "успешно"
    else "ошибка"

  private def httpState(session: DiagnosticSession): String =
    if session.httpResults.isEmpty then "не проверялось"
    else if session.httpResults.exists(result => !result.gotResponse) then "недоступен"
    else if session.httpResults.exists(result => result.status == netdiag.model.CheckStatus.Warning) then "медленно"
    else "успешно"

  private def hopsText(session: DiagnosticSession): String =
    session.traceResult match
      case Some(result) => result.hops.size.toString
      case None         => "нет данных"

  private def percentText(value: Option[Double]): String =
    value match
      case Some(number) => f"$number%.0f %%"
      case None         => "нет данных"

  private def millisText(value: Option[Long]): String =
    value match
      case Some(number) => s"$number мс"
      case None         => "нет данных"


  private def changes(first: DiagnosticSession, second: DiagnosticSession): List[String] =
    List(
      compareLoss("шлюза", gatewayLoss(first), gatewayLoss(second)),
      compareLoss("внешнего узла", externalLoss(first), externalLoss(second)),
      compareLatency(externalLatency(first), externalLatency(second)),
      compareState("DNS", dnsState(first), dnsState(second)),
      compareState("HTTP", httpState(first), httpState(second)),
      routeChange(first, second),
      conclusionChange(first, second)
    ).flatten

  private def routeChange(first: DiagnosticSession, second: DiagnosticSession): Option[String] =
    val before = first.traceResult.map(_.hops.size)
    val after = second.traceResult.map(_.hops.size)
    Option.when(before != after)(
      s"маршрут изменился: было переходов ${hopsText(first)}, стало ${hopsText(second)}"
    )

  private def conclusionChange(first: DiagnosticSession, second: DiagnosticSession): Option[String] =
    Option.when(first.conclusion.kind != second.conclusion.kind)(
      s"заключение изменилось: было «${first.conclusion.title}», стало «${second.conclusion.title}»"
    )

  private def compareLoss(name: String, first: Option[Double], second: Option[Double]): Option[String] =
    (first, second) match
      case (Some(before), Some(after)) =>
        if after > before + lossDifference then
          Some(s"качество соединения до $name ухудшилось: потери выросли с ${percentText(first)} до ${percentText(second)}")
        else if before > after + lossDifference then
          Some(s"качество соединения до $name улучшилось: потери снизились с ${percentText(first)} до ${percentText(second)}")
        else None
      case _ => None

  private def compareLatency(first: Option[Long], second: Option[Long]): Option[String] =
    (first, second) match
      case (Some(before), Some(after)) =>
        val grew = after - before
        if grew > latencyDifferenceMs && after > before * latencyShare then
          Some(s"задержка выросла с ${millisText(first)} до ${millisText(second)}")
        else if before - after > latencyDifferenceMs && before > after * latencyShare then
          Some(s"задержка снизилась с ${millisText(first)} до ${millisText(second)}")
        else None
      case _ => None

  private def compareState(name: String, first: String, second: String): Option[String] =
    if first == second then None
    else if first == "успешно" && second == "недоступен" then Some(s"$name перестал отвечать")
    else if first == "недоступен" && second == "успешно" then Some(s"$name снова отвечает")
    else if first == "успешно" && second == "медленно" then Some(s"$name отвечает медленнее прежнего")
    else if first == "медленно" && second == "успешно" then Some(s"$name снова отвечает быстро")
    else if first == "успешно" && second == "ошибка" then Some(s"появилась ошибка $name")
    else if first == "ошибка" && second == "успешно" then Some(s"ошибка $name больше не наблюдается")
    else if first == "не проверялось" then Some(s"в новом запуске выполнена проверка $name: $second")
    else if second == "не проверялось" then Some(s"в новом запуске проверка $name не выполнялась")
    else Some(s"изменилось состояние $name: было «$first», стало «$second»")
