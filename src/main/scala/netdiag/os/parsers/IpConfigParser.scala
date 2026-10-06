package netdiag.os.parsers

import netdiag.model.InterfaceInfo

case class ParsedInterfaces(
    interfaces: List[InterfaceInfo],
    gateway: Option[String],
    defaultRoutePresent: Boolean,
    recognized: Boolean
)

object IpConfigParser:

  private val gatewayWords = List("основнойшлюз", "defaultgateway", "шлюз")
  private val addressWords = List("ipv4-адрес", "ipv4address", "ipv4")
  private val dnsWords = List("dns-серверы", "dnsservers", "dns-сервер", "dnsserver")
  private val mediaStateWords = List("состояниеносителя", "mediastate")
  private val descriptionWords = List("описание", "description")
  private val activeWords = List("включено", "enabled", "подключено", "connected")
  private val disabledWords = List("отключено", "disabled", "отключен", "disconnected")
  private val zeroAddresses = List("0.0.0.0", "::")
  private val virtualWords = List(
    "vpn",
    "tun",
    "tap",
    "virtual",
    "виртуал",
    "teredo",
    "loopback",
    "bluetooth",
    "wifi direct",
    "wi-fi direct",
    "wireless direct",
    "host-only",
    "hostonly",
    "npcap",
    "vmware",
    "virtualbox"
  )

  def parse(output: String): ParsedInterfaces =
    val interfaces = splitIntoAdapters(TextTools.lines(output)).map(toInterfaceInfo)
    val gateway = findGateway(interfaces)
    ParsedInterfaces(interfaces, gateway, gateway.isDefined, interfaces.nonEmpty)

  // делит вывод на имя адаптера и список его полей
  private def splitIntoAdapters(lines: List[String]): List[(String, List[String])] =
    val result = List.newBuilder[(String, List[String])]
    var currentName: Option[String] = None
    var currentLines = List.newBuilder[String]

    def closeBlock(): Unit =
      if currentName.isDefined then
        result += ((currentName.get, currentLines.result()))
      currentName = None
      currentLines = List.newBuilder[String]

    for line <- lines do
      if isFieldLine(line) then
        // Первый блок ipconfig содержит общие сведения о системе, а не об адаптере.
        if currentName.isDefined then currentLines += line
      else if line.endsWith(":") then
        closeBlock()
        currentName = Some(trimAdapterName(line))
      else if isAddressList(line) then
        if currentName.isDefined then currentLines += line
      else
        ()

    closeBlock()
    result.result()

  //описание. . . : Значение
  private def isFieldLine(line: String): Boolean =
    val colonPosition = line.indexOf(":")
    if colonPosition <= 0 then false
    else line.take(colonPosition).contains(".")

  //строка со списком адресов без названия поля
  private def isAddressList(line: String): Boolean =
    val items = line.split("\\s+").toList
    items.nonEmpty && items.forall(item => TextTools.isIpv4(item.takeWhile(character => character != '(')))

  private def trimAdapterName(line: String): String =
    val name = line.dropRight(1).trim
    val lower = name.toLowerCase
    val prefixes = List("неизвестный адаптер", "unknown adapter", "адаптер", "adapter")
    var result = name
    var index = 0
    var found = false
    while !found && index < prefixes.length do
      val prefix = prefixes(index)
      if lower.startsWith(prefix) then
        val rest = name.drop(prefix.length).trim
        if rest.nonEmpty then
          result = rest
          found = true
      index += 1
    result

  private def toInterfaceInfo(block: (String, List[String])): InterfaceInfo =
    val name = block._1
    val pairs = List.newBuilder[(String, String)]
    for line <- block._2 do
      pairs += splitField(line)
    val fields = pairs.result()

    val addresses = collectValues(fields, addressWords)
    val dnsServers = collectValues(fields, dnsWords)
    val gateways = collectValues(fields, gatewayWords, gatewaysIn)
      .filter(address => !zeroAddresses.contains(address))
    val mediaState = firstValue(fields, mediaStateWords)
    val description = firstValue(fields, descriptionWords).getOrElse("")

    val hasAddress = addresses.exists(address => !zeroAddresses.contains(address))
    val active = isActive(mediaState, hasAddress)

    InterfaceInfo(
      name = name,
      description = description,
      active = active,
      ipv4Addresses = addresses.filter(address => !zeroAddresses.contains(address)),
      gateway = preferredGateway(gateways),
      dnsServers = dnsServers
    )

  //разделяет строку на название поля и значение
  private def splitField(line: String): (String, String) =
    if !isFieldLine(line) then ("", line.trim)
    else
      val colonPosition = line.indexOf(":")
      val label = line.take(colonPosition).replace(".", "").replace(" ", "").trim.toLowerCase
      (label, line.drop(colonPosition + 1).trim)

  private def matches(label: String, words: List[String]): Boolean =
    var result = false
    for word <- words do
      if label.startsWith(word) then result = true
    result

  private def firstValue(fields: List[(String, String)], words: List[String]): Option[String] =
    var result: Option[String] = None
    for (label, value) <- fields do
      if result.isEmpty && matches(label, words) && value.nonEmpty then result = Some(value)
    result

  private def collectValues(fields: List[(String, String)], words: List[String]): List[String] =
    collectValuesFor(fields, words, addressesIn)

  private def collectValues(
      fields: List[(String, String)],
      words: List[String],
      extract: String => List[String]
  ): List[String] =
    collectValuesFor(fields, words, extract)

  //собирает днс адреса
  private def collectValuesFor(
      fields: List[(String, String)],
      words: List[String],
      extract: String => List[String]
  ): List[String] =
    val result = List.newBuilder[String]
    var collecting = false
    for (label, value) <- fields do
      if label.nonEmpty then
        collecting = matches(label, words)
        if collecting then
          for address <- extract(value) do result += address
      else if collecting then
        for address <- extract(value) do result += address
    result.result().distinct

  //извлекает адреса
  private def addressesIn(value: String): List[String] =
    val result = List.newBuilder[String]
    for item <- value.split("\\s+").toList do
      val address = item.takeWhile(character => character != '(')
      if TextTools.isIpv4(address) then result += address
    result.result()

  
  private def gatewaysIn(value: String): List[String] =
    TextTools.ipAddresses(value)

  private def preferredGateway(gateways: List[String]): Option[String] =
    gateways.find(address => TextTools.isIpv4(address)).orElse(gateways.headOption)

  //активен или нет адаптер
  private def isActive(mediaState: Option[String], hasAddress: Boolean): Boolean =
    mediaState match
      case Some(state) =>
        if TextTools.containsAny(state, disabledWords) then false
        else if TextTools.containsAny(state, activeWords) then true
        else hasAddress
      case None => hasAddress

  
  private def findGateway(interfaces: List[InterfaceInfo]): Option[String] =
    val candidates = interfaces.filter(info => info.active && info.gateway.isDefined)
    candidates.find(isMainAdapter)
      .orElse(candidates.headOption)
      .flatMap(info => info.gateway)

  private def isMainAdapter(info: InterfaceInfo): Boolean =
    hasPrivateIpv4(info) && !hasVirtualName(info)

  private def hasPrivateIpv4(info: InterfaceInfo): Boolean =
    info.ipv4Addresses.exists(isPrivateIpv4)

  private def hasVirtualName(info: InterfaceInfo): Boolean =
    val text = (info.name + " " + info.description).toLowerCase
    virtualWords.exists(word => text.contains(word))

  //определяет приватный адрес
  private def isPrivateIpv4(address: String): Boolean =
    if !TextTools.isIpv4(address) then false
    else
      val octets = address.split("\\.").map(part => part.toInt)
      octets(0) == 10
      || (octets(0) == 172 && octets(1) >= 16 && octets(1) <= 31)
      || (octets(0) == 192 && octets(1) == 168)
