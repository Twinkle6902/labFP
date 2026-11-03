package netdiag.os.parsers

import netdiag.os.OsDetector

class CurlParserSuite extends munit.FunSuite:

  private def marker(fields: String): String =
    s"${OsDetector.CurlMarker} $fields"

  test("успешный ответ: код, время и итоговый адрес") {
    val stdout =
      "HTTP/1.1 200 OK\nContent-Type: text/html\n" +
        marker("code=200 time=0.312000 connect=0.015000 redirects=0 " +
          "url=https://example.com/ ssl=0 ip=93.184.216.34")
    val info = CurlParser.parse(stdout, "", Some(0))
    assertEquals(info.code, Some(200))
    assertEquals(info.elapsedMs, 312L)
    assertEquals(info.connectMs, Some(15L))
    assertEquals(info.finalUrl, Some("https://example.com/"))
    assertEquals(info.redirects, 0)
    assert(info.connected, "соединение установлено")
    assert(!info.tlsError, "ошибки TLS нет")
    assert(!info.timedOut, "таймаута нет")
  }

  test("перенаправления учитываются") {
    val stdout = marker("code=200 time=1.5 connect=0.02 redirects=3 url=https://example.com/final ssl=0 ip=1.2.3.4")
    val info = CurlParser.parse(stdout, "", Some(0))
    assertEquals(info.redirects, 3)
    assertEquals(info.finalUrl, Some("https://example.com/final"))
  }

  test("ошибка сервера 404 — это ответ сервера, а не сбой приложения") {
    val stdout = "HTTP/1.1 404 Not Found\n" + marker("code=404 time=0.1 connect=0.01 redirects=0 url=https://example.com/missing ssl=0 ip=1.2.3.4")
    val info = CurlParser.parse(stdout, "", Some(0))
    assertEquals(info.code, Some(404))
    assert(info.code.isDefined, "ответ сервера получен")
    assertEquals(info.errorMessage, None)
  }

  test("отказ в соединении распознаётся") {
    val stderr = "curl: (7) Failed to connect to example.com port 443 after 21 ms"
    val info = CurlParser.parse("", stderr, Some(7))
    assert(!info.connected, "соединение не установлено")
    assertEquals(info.code, None)
    assert(info.errorMessage.isDefined, "ожидалось сообщение об ошибке")
  }

  test("ошибка DNS распознаётся") {
    val stderr = "curl: (6) Could not resolve host: no-such-host.invalid"
    val info = CurlParser.parse("", stderr, Some(6))
    assertEquals(info.code, None)
    assert(info.errorMessage.exists(message => message.contains("разрешить")), "ожидалась ошибка DNS")
  }

  test("превышение времени ожидания распознаётся") {
    val stderr = "curl: (28) Operation timed out after 10001 milliseconds"
    val info = CurlParser.parse("", stderr, Some(28))
    assert(info.timedOut, "ожидалось распознавание таймаута")
    assertEquals(info.errorMessage, Some("превышено время ожидания"))
  }

  test("ошибка TLS распознаётся по коду проверки сертификата") {
    val stdout = marker("code=000 time=0.2 connect=0.01 redirects=0 url=https://self-signed.example ssl=60 ip=1.2.3.4")
    val info = CurlParser.parse(stdout, "", Some(60))
    assert(info.tlsError, "ожидалось распознавание ошибки TLS")
  }

  test("вывод без служебной строки не приводит к аварии") {
    val info = CurlParser.parse("HTTP/1.1 200 OK\n", "", Some(0))
    assertEquals(info.code, None)
    assertEquals(info.elapsedMs, 0L)
  }
