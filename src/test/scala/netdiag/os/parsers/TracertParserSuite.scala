package netdiag.os.parsers

import netdiag.error.ParseError

class TracertParserSuite extends munit.FunSuite:

  private def recognized(text: String): RouteTrace =
    TracertParser.parse(text) match
      case Right(value) => value
      case Left(error)  => fail(s"вывод tracert не распознан: ${error.describe.mkString("; ")}")

  private val russian =
    """
      |Трассировка маршрута к example.com [93.184.216.34]
      |с максимальным числом прыжков 30:
      |
      |  1    <1 мс    <1 мс    <1 мс  192.168.3.1
      |  2     8 мс     9 мс     8 мс  10.15.0.1
      |  3     *        *        *     *
      |  4    34 мс    35 мс    34 мс  203.0.113.18
      |  5    42 мс    41 мс    42 мс  93.184.216.34
      |
      |Трассировка завершена.
      |""".stripMargin

  private val english =
    """
      |Tracing route to example.com [93.184.216.34] over a maximum of 30 hops
      |
      |  1     1 ms     1 ms     1 ms  192.168.3.1
      |  2     8 ms     9 ms     8 ms  10.15.0.1
      |  3    34 ms    35 ms    34 ms  93.184.216.34
      |
      |Trace complete.
      |""".stripMargin

  test("русский вывод: переходы и их номера") {
    val trace = recognized(russian)
    assertEquals(trace.hops.size, 5)
    assertEquals(trace.hops(0).index, 1)
    assertEquals(trace.hops(4).index, 5)
  }

  test("адрес каждого ответившего узла") {
    val trace = recognized(russian)
    assertEquals(trace.hops(0).address, Some("192.168.3.1"))
    assertEquals(trace.hops(3).address, Some("203.0.113.18"))
    assertEquals(trace.hops(4).address, Some("93.184.216.34"))
  }

  test("переход без ответа распознаётся") {
    val trace = recognized(russian)
    assertEquals(trace.hops(2).address, None)
    assertEquals(trace.hops(2).timesMs, List.empty)
  }

  test("задержки собираются в порядке их появления") {
    val trace = recognized(russian)
    assertEquals(trace.hops(1).timesMs, List(8L, 9L, 8L))
  }

  test("значение «<1 мс» читается как ноль") {
    val trace = recognized(russian)
    assertEquals(trace.hops(0).timesMs, List(0L, 0L, 0L))
  }

  test("цель достигнута, если последний адрес совпал с заголовком") {
    val trace = recognized(russian)
    assertEquals(trace.headerAddress, Some("93.184.216.34"))
    assert(trace.reachedTarget, "цель должна считаться достигнутой")
  }

  test("цель не достигнута, если маршрут оборвался") {
    val text =
      """
        |Трассировка маршрута к example.com [93.184.216.34]
        |с максимальным числом прыжков 30:
        |
        |  1    <1 мс    <1 мс    <1 мс  192.168.3.1
        |  2     *        *        *     *
        |
        |""".stripMargin
    val trace = recognized(text)
    assert(!trace.reachedTarget, "цель не должна считаться достигнутой")
  }

  test("пропуск промежуточного узла не считается обрывом маршрута") {
    val trace = recognized(russian)
    assertEquals(trace.hops.count(hop => !hop.answered), 1)
    assert(trace.reachedTarget, "маршрут с пропуском узла остаётся рабочим")
  }

  test("английский вывод разбирается так же") {
    val trace = recognized(english)
    assertEquals(trace.hops.size, 3)
    assertEquals(trace.hops(0).timesMs, List(1L, 1L, 1L))
    assert(trace.reachedTarget, "цель должна считаться достигнутой")
  }

  test("вывод без переходов не распознаётся") {
    assertEquals(
      TracertParser.parse("Трассировка маршрута к example.com"),
      Left(ParseError.UnrecognizedFormat("tracert"))
    )
    assertEquals(TracertParser.parse(""), Left(ParseError.EmptyOutput("tracert")))
  }

  test("текст утилиты после звёздочек не принимается за адрес") {
    val text =
      """
        |Трассировка маршрута к example.com [93.184.216.34]
        |с максимальным числом прыжков 8:
        |
        |  1     1 мс     1 мс     1 мс  192.168.3.1
        |  8     *        *        *     Превышен интервал ожидания для запроса.
        |
        |""".stripMargin
    val trace = recognized(text)
    assertEquals(trace.hops.size, 2)
    assertEquals(trace.hops(1).address, None)
    assertEquals(trace.hops(1).timesMs, List.empty)
  }

  test("адрес в квадратных скобках распознаётся") {
    val text =
      """
        |Трассировка маршрута к example.com [93.184.216.34]
        |с максимальным числом прыжков 8:
        |
        |  1     1 мс     1 мс     1 мс  router [192.168.3.1]
        |  2    34 мс    34 мс    34 мс  example.com [93.184.216.34]
        |
        |""".stripMargin
    val trace = recognized(text)
    assertEquals(trace.hops(0).address, Some("192.168.3.1"))
    assert(trace.reachedTarget, "цель должна считаться достигнутой")
  }

  test("IPv6-адреса переходов распознаются") {
    val text =
      """
        |Трассировка маршрута к example.com [2a00:1e88:480a::1]
        |с максимальным числом прыжков 8:
        |
        |  1     1 мс     1 мс     1 мс  2a00:1e88:f:b3::1
        |  2    31 мс    30 мс    29 мс  2a00:1e88:480a::1
        |
        |""".stripMargin
    val trace = recognized(text)
    assertEquals(trace.hops(0).address, Some("2a00:1e88:f:b3::1"))
    assertEquals(trace.hops(1).address, Some("2a00:1e88:480a::1"))
    assert(trace.reachedTarget, "цель должна считаться достигнутой")
  }
