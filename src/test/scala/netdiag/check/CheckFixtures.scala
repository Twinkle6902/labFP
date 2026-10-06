package netdiag.check

import netdiag.config.{Profile, Thresholds}
import netdiag.log.Logger
import netdiag.model.{CheckStatus, CheckType}
import netdiag.os.OsDetector

/** Общий профиль для тестов проверок. */
object CheckFixtures:

  val thresholds = Thresholds(
    warningLatencyMilliseconds = 100,
    criticalLatencyMilliseconds = 300,
    warningPacketLossPercent = 5.0,
    criticalPacketLossPercent = 20.0,
    warningHttpTimeMilliseconds = 2000
  )

  val profile: Profile = Profile(
    name = "test",
    description = "Профиль для тестов",
    gateway = "192.168.1.1",
    externalIpTargets = List("1.1.1.1"),
    dnsNames = List("example.com"),
    httpTargets = List("https://example.com"),
    traceTarget = "example.com",
    pingCount = 4,
    timeoutMilliseconds = 2000,
    maximumRouteHops = 20,
    thresholds = thresholds
  )

  val ipconfigOutput: String =
    """
      |Настройка протокола IP для Windows
      |
      |Адаптер Ethernet Ethernet:
      |
      |   Описание. . . . . . . . . . . . : Realtek PCIe GbE Family Controller
      |   Состояние носителя. . . . . . . : Включено
      |   IPv4-адрес. . . . . . . . . . . : 192.168.3.2(Основной)
      |   Основной шлюз. . . . . . . . . : 192.168.3.1
      |   DNS-серверы. . . . . . . . . . : 192.168.3.1
      |""".stripMargin

  val pingGood: String =
    """
      |Обмен пакетами с 1.1.1.1 по с 32 байтами данных:
      |Ответ от 1.1.1.1: число байт=32 время=20мс TTL=64
      |Ответ от 1.1.1.1: число байт=32 время=25мс TTL=64
      |Ответ от 1.1.1.1: число байт=32 время=22мс TTL=64
      |Ответ от 1.1.1.1: число байт=32 время=21мс TTL=64
      |
      |Статистика Ping для 1.1.1.1:
      |    Пакетов: отправлено = 4, получено = 4, потеряно = 0
      |    (0% потерь)
      |Приблизительное время приема-передачи в мс:
      |    Минимальное = 20мсек, Максимальное = 25 мсек, Среднее = 22 мсек
      |""".stripMargin

  val pingLosses: String =
    """
      |Обмен пакетами с 1.1.1.1 по с 32 байтами данных:
      |Ответ от 1.1.1.1: число байт=32 время=20мс TTL=64
      |Превышен интервал ожидания для запроса.
      |Превышен интервал ожидания для запроса.
      |Превышен интервал ожидания для запроса.
      |
      |Статистика Ping для 1.1.1.1:
      |    Пакетов: отправлено = 4, получено = 1, потеряно = 3
      |    (75% потерь)
      |Приблизительное время приема-передачи в мс:
      |    Минимальное = 20мсек, Максимальное = 20 мсек, Среднее = 20 мсек
      |""".stripMargin

  val pingSilent: String =
    """
      |Статистика Ping для 1.1.1.1:
      |    Пакетов: отправлено = 4, получено = 0, потеряно = 4
      |    (100% потерь)
      |""".stripMargin

  val nslookupOk: String =
    """
      |Сервер:  UnKnown
      |Address:  192.168.3.1
      |
      |Имя:     example.com
      |Адреса:  93.184.216.34
      |""".stripMargin

  val curlOk: String =
    "HTTP/1.1 200 OK\n" +
      s"${OsDetector.CurlMarker} code=200 time=0.312 connect=0.015 redirects=0 " +
      "url=https://example.com/ ssl=0 ip=93.184.216.34"

  val curlServerError: String =
    "HTTP/1.1 503 Service Unavailable\n" +
      s"${OsDetector.CurlMarker} code=503 time=0.100 connect=0.010 redirects=0 " +
      "url=https://example.com/ ssl=0 ip=93.184.216.34"

  val tracertOutput: String =
    """
      |Трассировка маршрута к example.com [93.184.216.34]
      |с максимальным числом прыжков 20:
      |
      |  1    <1 мс    <1 мс    <1 мс  192.168.3.1
      |  2     8 мс     9 мс     8 мс  10.15.0.1
      |  3     *        *        *     *
      |  4    34 мс    35 мс    34 мс  93.184.216.34
      |
      |Трассировка завершена.
      |""".stripMargin

  /** Ответы подставного запуска для всех утилит профиля. */
  def responses(
      ipconfig: String = ipconfigOutput,
      ping: String = pingGood,
      nslookup: String = nslookupOk,
      curl: String = curlOk,
      tracert: String = tracertOutput
  ): Map[String, netdiag.process.CommandResult] =
    Map(
      "ipconfig /all" -> FakeCommandRunner.result("ipconfig /all", ipconfig),
      "ping 192.168.1.1" -> FakeCommandRunner.result("ping 192.168.1.1", ping),
      "ping 1.1.1.1" -> FakeCommandRunner.result("ping 1.1.1.1", ping),
      "nslookup example.com" -> FakeCommandRunner.result("nslookup example.com", nslookup),
      "curl https://example.com" -> FakeCommandRunner.result("curl https://example.com", curl),
      "tracert example.com" -> FakeCommandRunner.result("tracert example.com", tracert)
    )

  val allTools = FakeCommandRunner.tools(OsDetector.requiredTools)

  val logger = Logger.disabled
