import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._
import sbt.*

object Dependencies {

  val catsCore = "org.typelevel" %% "cats-core" % "2.13.0"
  val catsEffect = "org.typelevel" %% "cats-effect" % "3.7.1"
  val munitCatsEffect = "org.typelevel" %% "munit-cats-effect" % "2.1.0" % Test
  val catsEffectTestkit = "org.typelevel" %% "cats-effect-testkit" % "3.7.1" % Test

  val scala213 = "2.13.18"
  val scala3 = "3.3.8"

  val testcontainers = Seq(
    "org.testcontainers" % "testcontainers" % "2.0.5" % Test,
    "org.slf4j" % "slf4j-nop" % "1.7.36" % Test,
  )

  val httpClientVersion = "0.2.0-SNAPSHOT"
  val httpClient = "io.github.kots-projects.http" %% "kots-http-client-core" % httpClientVersion
  val httpClientTestkit = "io.github.kots-projects.http" %% "kots-http-client-testkit" % httpClientVersion % Test

  val common = Seq(catsCore, catsEffect, munitCatsEffect, catsEffectTestkit)

  /** The java.time api for a platform that has none of its own. */
  val javaTime = Def.setting("io.github.cquiroz" %%% "scala-java-time" % "2.6.0")

  /** The common libraries built for whichever platform the project targets. */
  val crossCommon = Def.setting(
    Seq(
      "org.typelevel" %%% "cats-core" % "2.13.0",
      "org.typelevel" %%% "cats-effect" % "3.7.1",
      "org.typelevel" %%% "munit-cats-effect" % "2.1.0" % Test,
      "org.typelevel" %%% "cats-effect-testkit" % "3.7.1" % Test,
    ),
  )
}