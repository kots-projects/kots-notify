import Dependencies.*

lazy val commonSettings = Seq(
  organization := "io.github.kots-projects.notify",
  licenses := List("LGPL-3.0-or-later" -> url("https://www.gnu.org/licenses/lgpl-3.0.html")),
  publishTo := Some(Registry.publishing("kots-notify")),
  credentials ++= Registry.credentials,
  resolvers += Registry.resolver("kots-notify"),
  version := "0.4.1-SNAPSHOT",
  scalaVersion := scala213,
  crossScalaVersions := Seq(scala213, scala3),
  libraryDependencies ++= common,
  scalacOptions ++= ScalacOptions.forVersion(scalaVersion.value),
  Test / publishArtifact := false,
  coverageEnabled := true,
  coverageMinimumStmtTotal := 85,
  coverageFailOnMinimum := true,
)

lazy val root = (project in file("."))
  .settings(commonSettings)
  .settings(name := "kots-notify", publish / skip := true)
  .aggregate(core.jvm, core.js, mem, data, smtp, twilio, slack, telegram, whatsapp)

lazy val core = crossProject(JSPlatform, JVMPlatform).crossType(CrossType.Full).in(file("modules/core"))
  .settings(commonSettings)
  .settings(name := "kots-notify-core", libraryDependencies --= common, libraryDependencies ++= crossCommon.value ++ Seq(pluginCore.value, i18n.value))
  .jsSettings(
    libraryDependencies += javaTime.value,
    coverageEnabled := scalaVersion.value.startsWith("2."),
    scalacOptions += {
      val root = (ThisBuild / baseDirectory).value.toURI.toString
      if (scalaVersion.value.startsWith("3")) s"-scalajs-mapSourceURI:$root" else s"-P:scalajs:mapSourceURI:$root"
    },
  )

lazy val mem = project
  .in(file("modules/mem"))
  .settings(commonSettings)
  .settings(name := "kots-notify-mem")
  .dependsOn(core.jvm % "compile->compile;test->test")

lazy val data = project
  .in(file("modules/data"))
  .settings(commonSettings)
  .settings(name := "kots-notify-data")
  .settings(libraryDependencies ++= Seq(dataCore, dataNet, dataPg))
  .dependsOn(core.jvm % "compile->compile;test->test")

lazy val smtp = project
  .in(file("modules/smtp"))
  .settings(commonSettings)
  .settings(name := "kots-notify-smtp")
  .settings(libraryDependencies += httpClient % Test)
  .dependsOn(core.jvm % "compile->compile;test->test")

lazy val twilio = project
  .in(file("modules/twilio"))
  .settings(commonSettings)
  .settings(name := "kots-notify-twilio")
  .settings(libraryDependencies ++= Seq(httpClient, httpClientJson, jawnParser, httpClientTestkit))
  .dependsOn(core.jvm % "compile->compile;test->test", mem % "test->compile")

lazy val slack = project
  .in(file("modules/slack"))
  .settings(commonSettings)
  .settings(name := "kots-notify-slack")
  .settings(libraryDependencies ++= Seq(httpClient, httpClientJson, jawnParser, httpClientTestkit))
  .dependsOn(core.jvm % "compile->compile;test->test")

lazy val telegram = project
  .in(file("modules/telegram"))
  .settings(commonSettings)
  .settings(name := "kots-notify-telegram")
  .settings(libraryDependencies ++= Seq(httpClient, httpClientJson, jawnParser, httpClientTestkit))
  .dependsOn(core.jvm % "compile->compile;test->test")
lazy val whatsapp = project
  .in(file("modules/whatsapp"))
  .settings(commonSettings)
  .settings(name := "kots-notify-whatsapp")
  .settings(libraryDependencies ++= Seq(httpClient, httpClientJson, jawnParser, httpClientTestkit))
  .dependsOn(core.jvm % "compile->compile;test->test", mem % "test->compile")
