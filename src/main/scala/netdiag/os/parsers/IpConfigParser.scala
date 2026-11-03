package netdiag.os.parsers

import netdiag.error.ParseError
import netdiag.model.InterfaceInfo

case class ParsedInterfaces(
    interfaces: List[InterfaceInfo],
    gateway: Option[String],
    defaultRoutePresent: Boolean
)

object IpConfigParser:

  private val toolName = "ipconfig"

  private val gatewayWords = List("основнойшлюз", "defaultgateway", "шлюз")
  private val addressWords = List("ipv4-адрес", "ipv4address", "ipv4")
  private val dnsWords = List("dns-серверы", "dnsservers", "dns-сервер", "dnsserver")
  private val mediaStateWords = List("состояниеносителя", "mediastate")
  private val descriptionWords = List("описание", "description")
  private val activeWords = List("включено", "enabled", "подключено", "connected")
  private val disabledWords = List("отключено", "disabled", "отключен", "disconnected")
  private val zeroAddresses = List("0.0.0.0", "::")
  private val adapterNamePrefixes = List("неизвестный адаптер", "unknown adapter", "адаптер", "adapter")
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

  def parse(output: String): Either[ParseError, ParsedInterfaces] =
    val lines = TextTools.lines(output)
    if lines.isEmpty then Left(ParseError.EmptyOutput(toolName))
    else
      val interfaces = splitIntoAdapters(lines).map(toInterfaceInfo)
      if interfaces.isEmpty then Left(ParseError.UnrecognizedFormat(toolName))
      else
        val gateway = findGateway(interfaces)
        Right(ParsedInterfaces(interfaces, gateway, gateway.isDefined))

  // делит вывод на имя адаптера и список его полей
  private def splitIntoAdapters(lines: List[String]): List[(String, List[String])] =
    val (currentName, currentLines, blocks) =
      lines.foldLeft((Option.empty[String], List.empty[String], List.empty[(String, List[String])])) {
        case ((name, collected, completed), line) =>
          if isFieldLine(line) || isAddressList(line) then
            (name, if name.isDefined then line :: collected else collected, completed)
          else if line.endsWith(":") then
            val closed = name.fold(completed)(previous => completed :+ ((previous, collected.reverse)))
            (Some(trimAdapterName(line)), List.empty, closed)
          else (name, collected, completed)
      }
    currentName
      .map(name => blocks :+ ((name, currentLines.reverse)))
      .getOrElse(blocks)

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
    adapterNamePrefixes.iterator
      .filter(prefix => lower.startsWith(prefix))
      .map(prefix => name.drop(prefix.length).trim)
      .find(rest => rest.nonEmpty)
      .getOrElse(name)

  private def toInterfaceInfo(block: (String, List[String])): InterfaceInfo =
    val (name, blockLines) = block
    val fields = blockLines.map(splitField)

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
    words.exists(word => label.startsWith(word))

  private def firstValue(fields: List[(String, String)], words: List[String]): Option[String] =
    fields.collectFirst {
      case (label, value) if matches(label, words) && value.nonEmpty => value
    }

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
    val (_, values) = fields.foldLeft((false, List.empty[String])) {
      case ((collecting, collected), (label, value)) =>
        if label.nonEmpty then
          val selected = matches(label, words)
          (selected, if selected then collected ::: extract(value) else collected)
        else if collecting then (collecting, collected ::: extract(value))
        else (collecting, collected)
    }
    values.distinct

  //извлекает адреса
  private def addressesIn(value: String): List[String] =
    value.split("\\s+").toList.flatMap { item =>
      val address = item.takeWhile(character => character != '(')
      Option.when(TextTools.isIpv4(address))(address)
    }

  private def gatewaysIn(value: String): List[String] =
    TextTools.ipAddresses(value)

  private def preferredGateway(gateways: List[String]): Option[String] =
    gateways.find(address => TextTools.isIpv4(address)).orElse(gateways.headOption)

  //активен или нет адаптер
  private def isActive(mediaState: Option[String], hasAddress: Boolean): Boolean =
    mediaState.fold(hasAddress) { state =>
      if TextTools.containsAny(state, disabledWords) then false
      else if TextTools.containsAny(state, activeWords) then true
      else hasAddress
    }

  private def findGateway(interfaces: List[InterfaceInfo]): Option[String] =
    val candidates = interfaces.filter(info => info.active && info.gateway.isDefined)
    candidates
      .find(isMainAdapter)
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
      address.split("\\.").toList.flatMap(part => part.toIntOption) match
        case first :: second :: _ =>
          first == 10
          || (first == 172 && second >= 16 && second <= 31)
          || (first == 192 && second == 168)
        case _ => false
