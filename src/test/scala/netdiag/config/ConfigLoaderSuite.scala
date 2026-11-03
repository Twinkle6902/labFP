package netdiag.config

class ConfigLoaderSuite extends munit.FunSuite:

  private def defaultTemplate: String =
    val stream = getClass.getResourceAsStream("/default-config.json")
    assert(stream != null, "шаблон default-config.json должен быть в ресурсах")
    try String(stream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
    finally stream.close()

  private def parse(text: String): AppConfig =
    ConfigLoader.parse(text) match
      case Right(config) => config
      case Left(error)   => fail(s"конфигурация не разобрана: ${error.describe.mkString("; ")}")

  test("шаблон конфигурации разбирается без ошибок") {
    val config = parse(defaultTemplate)
    assertEquals(config.defaultProfile, "home")
    assert(config.profiles.nonEmpty, "в шаблоне должны быть профили")
  }

  test("профили шаблона содержат все необходимые поля") {
    val config = parse(defaultTemplate)
    for name <- config.profileNames do
      val profile = config.profiles(name)
      assert(profile.externalIpTargets.nonEmpty, s"в профиле $name должны быть внешние цели")
      assert(profile.pingCount >= 1, s"в профиле $name должно быть не меньше одного пакета")
      assert(profile.timeoutMilliseconds >= 1, s"в профиле $name должно быть время ожидания")
      assert(profile.maximumRouteHops >= 1, s"в профиле $name должен быть лимит переходов")
  }

  test("профиль по умолчанию существует среди профилей") {
    val config = parse(defaultTemplate)
    assert(config.hasProfile(config.defaultProfile), "профиль по умолчанию должен существовать")
  }

  test("шаблон проходит проверку без ошибок") {
    val config = parse(defaultTemplate)
    val result = ConfigValidator.validate(config)
    assert(result.isValid, s"ожидались ошибки: ${result.errors.map(_.describe).mkString("; ")}")
  }

  test("профили из README присутствуют в шаблоне") {
    val config = parse(defaultTemplate)
    for name <- List("home", "university", "work", "hotspot", "service") do
      assert(config.hasProfile(name), s"в шаблоне должен быть профиль $name")
  }

  test("конфигурация переживает запись и повторное чтение") {
    val original = parse(defaultTemplate)
    val path = java.nio.file.Files.createTempFile("netdiag-config", ".json")
    try
      ConfigLoader.save(path, original) match
        case Right(_)    => ()
        case Left(error) => fail(s"не удалось сохранить конфигурацию: ${error.describe.mkString("; ")}")
      val restored = parse(String(java.nio.file.Files.readAllBytes(path)))
      assertEquals(restored.defaultProfile, original.defaultProfile)
      assertEquals(restored.logFile, original.logFile)
      assertEquals(restored.profileNames, original.profileNames)
      val before = original.profiles("home")
      val after = restored.profiles("home")
      assertEquals(after.pingCount, before.pingCount)
      assertEquals(after.externalIpTargets, before.externalIpTargets)
      assertEquals(after.thresholds.warningLatencyMilliseconds, before.thresholds.warningLatencyMilliseconds)
      assertEquals(after.thresholds.warningPacketLossPercent, before.thresholds.warningPacketLossPercent)
    finally
      java.nio.file.Files.deleteIfExists(path)
  }
