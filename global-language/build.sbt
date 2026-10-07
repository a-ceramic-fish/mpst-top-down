val scala3Version = "3.9.0"

lazy val root = project
  .in(file("."))
  .enablePlugins(JavaAppPackaging)
  .settings(
    name := "global-language",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    libraryDependencies += "org.scalameta" %% "munit" % "1.3.6" % Test,
    libraryDependencies += "org.scala-lang.modules" %% "scala-parser-combinators" % "2.4.0",

    Compile / doc / scalacOptions ++= Seq(
      "-project",
      name.value,
      "-project-version",
      version.value
    ),

    executableScriptName := "global-language"
  )
