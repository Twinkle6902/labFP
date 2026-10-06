package netdiag.process

import java.nio.file.{Files, Path, Paths}

case class ToolStatus(
    name: String,
    available: Boolean,
    path: Option[String]
)

case class ToolReport(tools: List[ToolStatus]):

  def available: List[ToolStatus] = tools.filter(tool => tool.available)

  def missing: List[ToolStatus] = tools.filter(tool => !tool.available)

  def isAvailable(name: String): Boolean =
    tools.exists(tool => tool.name == name && tool.available)

  def missingNames: List[String] = missing.map(tool => tool.name)

  def summary: String = s"available=${available.size}, missing=${missing.size}"

  def describe: List[String] =
    tools.map(tool =>
      if tool.available then s"[+] ${tool.name}  (${tool.path.getOrElse("")})"
      else s"[-] ${tool.name}"
    )

  def unavailableMessage: List[String] =
    if missing.isEmpty then List.empty
    else
      val names = missingNames.mkString(", ")
      List(
        "",
        "Проверка маршрута и часть других проверок будут недоступны:",
        s"не найдены утилиты: $names.",
        "Остальные проверки продолжат выполняться."
      )
//нахождение утилит в path
object ToolLocator:

  private val windowsExtensions = List("", ".exe", ".com", ".bat", ".cmd")

  def check(names: List[String]): ToolReport =
    val directories = pathDirectories()
    val statuses = List.newBuilder[ToolStatus]
    for name <- names do
      val found = findExecutable(name, directories)
      statuses += ToolStatus(name, found.isDefined, found)
    ToolReport(statuses.result())

  def pathDirectories(): List[Path] =
    val value = System.getenv("PATH")
    if value == null then List.empty
    else
      val result = List.newBuilder[Path]
      for part <- value.split(java.io.File.pathSeparator).toList do
        val text = part.trim
        if text.nonEmpty then
          try result += Paths.get(text)
          catch case _: Exception => ()
      result.result()

  def findExecutable(name: String, directories: List[Path]): Option[String] =
    var result: Option[String] = None
    var directoryIndex = 0
    while result.isEmpty && directoryIndex < directories.length do
      val directory = directories(directoryIndex)
      var extensionIndex = 0
      while result.isEmpty && extensionIndex < windowsExtensions.length do
        val candidate = directory.resolve(name + windowsExtensions(extensionIndex))
        if Files.isRegularFile(candidate) then result = Some(candidate.toString)
        extensionIndex += 1
      directoryIndex += 1
    result
