package netdiag.os.parsers

import netdiag.error.ParseError

class IpConfigParserSuite extends munit.FunSuite:

  private def parse(text: String): ParsedInterfaces =
    IpConfigParser.parse(text) match
      case Right(value) => value
      case Left(error)  => fail(s"вывод ipconfig не распознан: ${error.describe.mkString("; ")}")

  private val russian =
    """
      |Настройка протокола IP для Windows
      |
      |   Имя компьютера  . . . . . . . : msichto
      |   Тип узла. . . . . . . . . . . . : Гибридный
      |
      |Адаптер Ethernet Ethernet:
      |
      |   Описание. . . . . . . . . . . . : Realtek PCIe GbE Family Controller
      |   Физический адрес. . . . . . . : D8-43-AE-09-8B-59
      |   DHCP включен. . . . . . . . . . : Да
      |   Состояние носителя. . . . . . . : Включено
      |   IPv4-адрес. . . . . . . . . . . : 192.168.3.2(Основной)
      |   Маска подсети . . . . . . . . . : 255.255.255.0
      |   Основной шлюз. . . . . . . . . : 192.168.3.1
      |   DNS-серверы. . . . . . . . . . : 192.168.3.1
      |   8.8.8.8
      |   8.8.4.4
      |
      |Адаптер Ethernet Disconnected:
      |
      |   Описание. . . . . . . . . . . . : Disabled Adapter
      |   Состояние носителя. . . . . . . : Отключено
      |   IPv4-адрес. . . . . . . . . . . : 169.254.10.5(Основной)
      |   Основной шлюз. . . . . . . . . : 0.0.0.0
      |""".stripMargin

  private val english =
    """
      |Windows IP Configuration
      |
      |Ethernet adapter Ethernet:
      |
      |   Description . . . . . . . . . . : Realtek PCIe GbE Family Controller
      |   Media State . . . . . . . . . . : Enabled
      |   IPv4 Address. . . . . . . . . . : 192.168.3.2(Preferred)
      |   Subnet Mask . . . . . . . . . . : 255.255.255.0
      |   Default Gateway . . . . . . . . : 192.168.3.1
      |   DNS Servers . . . . . . . . . . : 192.168.3.1
      |""".stripMargin

  test("найдены интерфейсы") {
    val parsed = parse(russian)
    assertEquals(parsed.interfaces.size, 2)
    assertEquals(parsed.interfaces(0).name, "Ethernet Ethernet")
    assertEquals(parsed.interfaces(1).name, "Ethernet Disconnected")
  }

  test("описание интерфейса читается по-русски и по-английски") {
    val russianDescription = parse(russian).interfaces(0).description
    assertEquals(russianDescription, "Realtek PCIe GbE Family Controller")
    val englishDescription = parse(english).interfaces(0).description
    assertEquals(englishDescription, "Realtek PCIe GbE Family Controller")
  }

  test("IPv4-адрес и шлюз определяются") {
    val interface = parse(russian).interfaces(0)
    assertEquals(interface.ipv4Addresses, List("192.168.3.2"))
    assertEquals(interface.gateway, Some("192.168.3.1"))
  }

  test("DNS-серверы собираются из продолжений строк") {
    val interface = parse(russian).interfaces(0)
    assertEquals(interface.dnsServers, List("192.168.3.1", "8.8.8.8", "8.8.4.4"))
  }

  test("активность определяется по состоянию носителя") {
    val parsed = parse(russian)
    assert(parsed.interfaces(0).active, "подключённый интерфейс должен быть активным")
    assert(!parsed.interfaces(1).active, "отключённый интерфейс не должен быть активным")
  }

  test("активность определяется по наличию адреса, если состояния носителя нет") {
    val text =
      """
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . : Controller
        |   IPv4-адрес. . . . . . . . . . . : 10.0.0.5(Основной)
        |   Основной шлюз. . . . . . . . . : 10.0.0.1
        |""".stripMargin
    val parsed = parse(text)
    assert(parsed.interfaces(0).active, "интерфейс с адресом считается активным")
    assertEquals(parsed.gateway, Some("10.0.0.1"))
  }

  test("шлюз 0.0.0.0 не считается маршрутом по умолчанию") {
    val text =
      """
        |Адаптер Ethernet NoGateway:
        |
        |   Описание. . . . . . . . . . . . : Controller
        |   IPv4-адрес. . . . . . . . . . . : 10.0.0.5(Основной)
        |   Основной шлюз. . . . . . . . . : 0.0.0.0
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, None)
    assert(!parsed.defaultRoutePresent, "маршрута по умолчанию нет")
  }

  test("английский вывод разбирается так же") {
    val parsed = parse(english)
    assertEquals(parsed.interfaces.size, 1)
    assertEquals(parsed.gateway, Some("192.168.3.1"))
    assert(parsed.defaultRoutePresent, "маршрут по умолчанию есть")
  }

  test("вывод без адаптеров не распознаётся") {
    assertEquals(
      IpConfigParser.parse("Настройка протокола IP для Windows"),
      Left(ParseError.UnrecognizedFormat("ipconfig"))
    )
    assertEquals(IpConfigParser.parse(""), Left(ParseError.EmptyOutput("ipconfig")))
  }

  /** Реальный вывод ipconfig: у VPN-адаптера есть адрес и шлюз, у локального — нет. */
  test("реальный вывод: VPN-адаптер с адресом и шлюзом") {
    val text =
      """
        |Адаптер Ethernet Radmin VPN:
        |
        |   Описание. . . . . . . . . . . . . : Famatech Radmin VPN Ethernet Adapter
        |   IPv4-адрес. . . . . . . . . . . . : 26.182.129.58(Основной)
        |   Основной шлюз. . . . . . . . . . : 26.0.0.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.interfaces.size, 1)
    assertEquals(parsed.interfaces(0).ipv4Addresses, List("26.182.129.58"))
    assertEquals(parsed.interfaces(0).gateway, Some("26.0.0.1"))
    assert(parsed.interfaces(0).active, "адаптер с адресом активен")
    assertEquals(parsed.gateway, Some("26.0.0.1"))
  }

  test("реальный вывод: шлюз 0.0.0.0 не мешает найти шлюз следующего адаптера") {
    val text =
      """
        |Адаптер Ethernet vEthernet (Happ Tunnel):
        |
        |   Описание. . . . . . . . . . . . . : Happ Tunnel
        |   IPv4-адрес. . . . . . . . . . . . : 172.19.0.1(Основной)
        |   Основной шлюз. . . . . . . . . . : 0.0.0.0
        |
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   IPv4-адрес. . . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . . : 192.168.3.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.interfaces.size, 2)
    assertEquals(parsed.gateway, Some("192.168.3.1"))
  }

  test("реальный вывод: имя адаптера из перенесённой строки") {
    val text =
      """
        |Адаптер беспроводной локальной сети Подключение по локальной сети* 1:
        |
        |   Описание. . . . . . . . . . . . . : Microsoft Wi-Fi Direct Virtual Adapter
        |   Состояние носителя. . . . . . . : Отключено
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.interfaces(0).name, "беспроводной локальной сети Подключение по локальной сети* 1")
    assert(!parsed.interfaces(0).active, "отключённый адаптер не активен")
  }

  test("виртуальный адаптер с приватным адресом не заслоняет основной шлюз") {
    val text =
      """
        |Адаптер Ethernet TAP-Windows Adapter V9:
        |
        |   Описание. . . . . . . . . . . . . : TAP-Windows Adapter V9
        |   IPv4-адрес. . . . . . . . . . . . : 10.8.0.2(Основной)
        |   Основной шлюз. . . . . . . . . . : 10.8.0.1
        |
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   IPv4-адрес. . . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . . : 192.168.3.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, Some("192.168.3.1"))
  }

  test("виртуальный адаптер с публичным адресом не заслоняет основной шлюз") {
    val text =
      """
        |Адаптер Ethernet Radmin VPN:
        |
        |   Описание. . . . . . . . . . . . . : Famatech Radmin VPN Ethernet Adapter
        |   IPv4-адрес. . . . . . . . . . . . : 26.182.129.58(Основной)
        |   Основной шлюз. . . . . . . . . . : 26.0.0.1
        |
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   IPv4-адрес. . . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . . : 192.168.3.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, Some("192.168.3.1"))
  }

  test("если основной адаптер виртуальный, берётся его шлюз как единственный") {
    val text =
      """
        |Адаптер Ethernet TAP-Windows Adapter V9:
        |
        |   Описание. . . . . . . . . . . . . : TAP-Windows Adapter V9
        |   IPv4-адрес. . . . . . . . . . . . : 10.8.0.2(Основной)
        |   Основной шлюз. . . . . . . . . . : 10.8.0.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, Some("10.8.0.1"))
  }

  test("виртуальный адаптер не выбирается, даже если стоит первым") {
    val text =
      """
        |Адаптер Ethernet VirtualBox Host-Only Ethernet Adapter:
        |
        |   Описание. . . . . . . . . . . . . : VirtualBox Host-Only Ethernet Adapter
        |   IPv4-адрес. . . . . . . . . . . . : 192.168.56.1(Основной)
        |   Основной шлюз. . . . . . . . . . : 192.168.56.1
        |
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   IPv4-адрес. . . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . . : 192.168.3.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, Some("192.168.3.1"))
  }

  test("реальный вывод: IPv6-шлюз по ссылке не вытесняет IPv4-адрес") {
    val text =
      """
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . . : Realtek PCIe GbE Family Controller
        |   IPv4-адрес. . . . . . . . . . . . : 192.168.3.2(Основной)
        |   Основной шлюз. . . . . . . . . . : fe80::5228:73ff:fe04:df3%11
        |                                         192.168.3.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, Some("192.168.3.1"))
  }

  test("если шлюзов несколько, выбирается IPv4") {
    val text =
      """
        |Адаптер Ethernet Ethernet:
        |
        |   Описание. . . . . . . . . . . . . : Controller
        |   IPv4-адрес. . . . . . . . . . . . : 10.0.0.5(Основной)
        |   Основной шлюз. . . . . . . . . . : 64:ff9b::1
        |                                         10.0.0.1
        |""".stripMargin
    val parsed = parse(text)
    assertEquals(parsed.gateway, Some("10.0.0.1"))
  }
