package netdiag.os.parsers

class NsLookupParserSuite extends munit.FunSuite:

  private val russian =
    """
      |Сервер:  UnKnown
      |Address:  172.19.0.2
      |
      |Имя:     example.com
      |Адреса:  93.184.216.34
      |	  93.184.216.35
      |""".stripMargin

  private val english =
    """
      |Server:  UnKnown
      |Address:  192.168.3.1
      |
      |Name:     example.com
      |Address:  93.184.216.34
      |""".stripMargin

  test("русский вывод: имя разрешено") {
    val result = NsLookupParser.parse(russian)
    assert(result.resolved, "имя должно считаться разрешённым")
    assertEquals(result.addresses, List("93.184.216.34", "93.184.216.35"))
  }

  test("английский вывод: имя разрешено") {
    val result = NsLookupParser.parse(english)
    assert(result.resolved, "имя должно считаться разрешённым")
    assertEquals(result.addresses, List("93.184.216.34"))
  }

  test("адрес DNS-сервера отличается от адресов ответа") {
    val result = NsLookupParser.parse(russian)
    assertEquals(result.server, Some("172.19.0.2"))
    assert(!result.addresses.contains("172.19.0.2"), "адрес сервера не должен попасть в ответ")
  }

  test("неразрешённое имя") {
    val text =
      """
        |Сервер:  UnKnown
        |Address:  172.19.0.2
        |
        |*** Не удалось найти no-such-host-xyz-12345.invalid: Non-existent domain
        |""".stripMargin
    val result = NsLookupParser.parse(text)
    assert(!result.resolved, "несуществующее имя не считается разрешённым")
    assertEquals(result.addresses, List.empty)
  }

  test("пустой ответ") {
    val text =
      """
        |Сервер:  UnKnown
        |Address:  172.19.0.2
        |
        |""".stripMargin
    val result = NsLookupParser.parse(text)
    assert(!result.resolved, "пустой вывод не означает разрешение")
  }

  test("таймаут распознаётся") {
    val text =
      """
        |Сервер:  UnKnown
        |Address:  172.19.0.2
        |
        |Имя:     example.com
        |Запрос timed out
        |""".stripMargin
    val result = NsLookupParser.parse(text)
    assert(result.timedOut, "ожидалось распознавание таймаута")
    assert(!result.resolved, "при таймауте имя не считается разрешённым")
  }

  test("адреса IPv6 тоже собираются") {
    val text =
      """
        |Сервер:  UnKnown
        |Address:  172.19.0.2
        |
        |Имя:     example.com
        |Адреса:  2a06:98c1:3123:8000::
        |	  8.6.112.0
        |""".stripMargin
    val result = NsLookupParser.parse(text)
    assert(result.addresses.contains("8.6.112.0"), "ожидался адрес IPv4")
    assert(result.addresses.exists(address => address.contains(":")), "ожидался адрес IPv6")
  }

  /** Реальный вывод nslookup: название узла по-русски, адреса по-английски. */
  test("смешанный вывод: русское «Имя» и английское «Addresses»") {
    val text =
      """
        |Сервер:  UnKnown
        |Address:  172.19.0.2
        |
        |Имя:     example.com
        |Addresses:  2a06:98c1:3122:8000::
        |	  2a06:98c1:3123:8000::
        |	  8.47.69.0
        |	  8.6.112.0
        |""".stripMargin
    val result = NsLookupParser.parse(text)
    assert(result.resolved, "имя должно считаться разрешённым")
    assertEquals(result.server, Some("172.19.0.2"))
    assert(result.addresses.contains("8.47.69.0"), "ожидался адрес IPv4")
    assert(result.addresses.contains("8.6.112.0"), "ожидался второй адрес IPv4")
    assert(result.addresses.exists(address => address.contains(":")), "ожидался адрес IPv6")
  }
