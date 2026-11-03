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
    ToolReport(names.map { name =>
      val found = findExecutable(name, directories)
      ToolStatus(name, found.isDefined, found)
    })

  def pathDirectories(): List[Path] =
    Option(System.getenv("PATH")).toList
      .flatMap(value => value.split(java.io.File.pathSeparator).toList)
      .map(part => part.trim)
      .filter(text => text.nonEmpty)
      .flatMap(text => try Some(Paths.get(text)) catch case _: Exception => None)

  def findExecutable(name: String, directories: List[Path]): Option[String] =
    directories.view
      .flatMap(directory => windowsExtensions.map(extension => directory.resolve(name + extension)))
      .find(candidate => Files.isRegularFile(candidate))
      .map(candidate => candidate.toString)
