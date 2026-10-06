val scala3Version = "3.9.0"

lazy val root = project
  .in(file("."))
  .settings(
    name := "lab1",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    Compile / mainClass := Some("netdiag.Main"),

    libraryDependencies += "com.lihaoyi" %% "ujson" % "4.4.3",
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.6" % Test
  )
