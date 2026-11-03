package netdiag.os.parsers

import netdiag.error.ParseError

class PingParserSuite extends munit.FunSuite:

  private def recognized(text: String): PingStatistics =
    PingParser.parse(text) match
      case Right(value) => value
      case Left(error)  => fail(s"вывод ping не распознан: ${error.describe.mkString("; ")}")

  private val russianOk =
    """
      |Обмен пакетами с 1.1.1.1 по с 32 байтами данных:
      |Ответ от 1.1.1.1: число байт=32 время<1мс TTL=64
      |Ответ от 1.1.1.1: число байт=32 время<1мс TTL=64
      |Ответ от 1.1.1.1: число байт=32 время<1мс TTL=64
      |Ответ от 1.1.1.1: число байт=32 время<1мс TTL=64
      |
      |Статистика Ping для 1.1.1.1:
      |    Пакетов: отправлено = 4, получено = 4, потеряно = 0
      |    (0% потерь)
      |Приблизительное время приема-передачи в мс:
      |    Минимальное = 0мсек, Максимальное = 0 мсек, Среднее = 0 мсек
      |""".stripMargin

  private val russianWithLoss =
    """
      |Обмен пакетами с 1.1.1.1 по с 32 байтами данных:
      |Ответ от 1.1.1.1: число байт=32 время=21мс TTL=64
      |Превышен интервал ожидания для запроса.
      |Ответ от 1.1.1.1: число байт=32 время=184мс TTL=64
      |Превышен интервал ожидания для запроса.
      |
      |Статистика Ping для 1.1.1.1:
      |    Пакетов: отправлено = 4, получено = 2, потеряно = 2
      |    (50% потерь)
      |Приблизительное время приема-передачи в мс:
      |    Минимальное = 21мсек, Максимальное = 184 мсек, Среднее = 102 мсек
      |""".stripMargin

  private val englishOk =
    """
      |Pinging 10.255.255.255 with 32 bytes of data:
      |Reply from 10.255.255.255: bytes=32 time=12ms TTL=64
      |
      |Ping statistics for 10.255.255.255:
      |    Packets: Sent = 2, Received = 2, Lost = 0 (0% loss),
      |Approximate round trip times in milli-seconds:
      |    Minimum = 9ms, Maximum = 15ms, Average = 12ms
      |""".stripMargin

  private val unreachable =
    """
      |При проверке связи не удалось обнаружить узел 999.1.1.1.
      |Проверьте имя узла и повторите попытку.
      |""".stripMargin

  test("русский вывод: число отправленных, полученных и потерянных пакетов") {
    val statistics = recognized(russianOk)
    assertEquals(statistics.sent, 4)
    assertEquals(statistics.received, 4)
    assertEquals(statistics.lossPercent, 0.0)
  }

  test("русский вывод: минимальная, максимальная и средняя задержка") {
    val statistics = recognized(russianWithLoss)
    assertEquals(statistics.minMs, Some(21L))
    assertEquals(statistics.maxMs, Some(184L))
    assertEquals(statistics.avgMs, Some(102L))
  }

  test("английский вывод разбирается так же, как русский") {
    val statistics = recognized(englishOk)
    assertEquals(statistics.sent, 2)
    assertEquals(statistics.received, 2)
    assertEquals(statistics.minMs, Some(9L))
    assertEquals(statistics.maxMs, Some(15L))
    assertEquals(statistics.avgMs, Some(12L))
  }

  test("процент потерь берётся из вывода") {
    val statistics = recognized(russianWithLoss)
    assertEquals(statistics.lossPercent, 50.0)
  }

  test("последовательные пропуски подсчитываются") {
    val statistics = recognized(russianWithLoss)
    assertEquals(statistics.timeoutsInRow, 1)
  }

  test("две подряд идущие потери считаются нестабильностью") {
    val text =
      """
        |Ответ от 1.1.1.1: число байт=32 время=10мс TTL=64
        |Превышен интервал ожидания для запроса.
        |Превышен интервал ожидания для запроса.
        |
        |Статистика Ping для 1.1.1.1:
        |    Пакетов: отправлено = 3, получено = 1, потеряно = 2
        |    (67% потерь)
        |Приблизительное время приема-передачи в мс:
        |    Минимальное = 10мсек, Максимальное = 10 мсек, Среднее = 10 мсек
        |""".stripMargin
    val statistics = recognized(text)
    assertEquals(statistics.timeoutsInRow, 2)
  }

  test("недоступный узел: пакеты не отправлены, потери 100 процентов") {
    val statistics = recognized(unreachable)
    assertEquals(statistics.sent, 0)
    assertEquals(statistics.received, 0)
    assertEquals(statistics.lossPercent, 100.0)
    assert(!statistics.answered, "узел не должен считаться ответившим")
  }

  test("неожиданный вывод не распознаётся") {
    assertEquals(PingParser.parse(""), Left(ParseError.EmptyOutput("ping")))
    assertEquals(PingParser.parse("какой-то посторонний текст"), Left(ParseError.UnrecognizedFormat("ping")))
  }

  test("процент потерь вычисляется, если в выводе его нет") {
    val text =
      """
        |Статистика Ping для 1.1.1.1:
        |    Пакетов: отправлено = 10, получено = 9, потеряно = 1
        |Приблизительное время приема-передачи в мс:
        |    Минимальное = 21мсек, Максимальное = 30 мсек, Среднее = 25 мсек
        |""".stripMargin
    val statistics = recognized(text)
    assertEquals(statistics.lossPercent, 10.0)
  }

  /** Реальный вывод ping: время «<1ms» не содержит знака равенства. */
  test("реальный вывод: задержки меньше миллисекунды") {
    val text =
      """
        |Pinging 10.255.255.255 with 32 bytes of data:
        |Reply from 10.255.255.255: bytes=32 time<1ms TTL=64
        |Reply from 10.255.255.255: bytes=32 time<1ms TTL=64
        |
        |Ping statistics for 10.255.255.255:
        |    Packets: Sent = 2, Received = 2, Lost = 0 (0% loss),
        |Approximate round trip times in milli-seconds:
        |    Minimum = 0ms, Maximum = 0ms, Average = 0ms
        |""".stripMargin
    val statistics = recognized(text)
    assertEquals(statistics.sent, 2)
    assertEquals(statistics.received, 2)
    assertEquals(statistics.lossPercent, 0.0)
    assertEquals(statistics.minMs, Some(0L))
    assertEquals(statistics.maxMs, Some(0L))
    assertEquals(statistics.avgMs, Some(0L))
  }
