import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._
import sbt.*

object Dependencies {

  val catsCore = "org.typelevel" %% "cats-core" % "2.13.0"
  val catsEffect = "org.typelevel" %% "cats-effect" % "3.7.1"
  val munitCatsEffect = "org.typelevel" %% "munit-cats-effect" % "2.1.0" % Test
  val catsEffectTestkit = "org.typelevel" %% "cats-effect-testkit" % "3.7.1" % Test

  val scala213 = "2.13.18"
  val scala3 = "3.3.8"

  val httpClientVersion = "0.2.0"
  val httpClient = "io.github.kots-projects.http" %% "kots-http-client-core" % httpClientVersion
  val httpClientTestkit = "io.github.kots-projects.http" %% "kots-http-client-testkit" % httpClientVersion % Test
  val httpClientJson = "io.github.kots-projects.http" %% "kots-http-client-json" % httpClientVersion

  val i18nVersion = "0.2.0"
  val i18n = Def.setting("io.github.kots-projects.i18n" %%% "kots-i18n-core" % i18nVersion)

  val dataVersion = "0.1.0"
  val dataCore = "io.github.kots-projects.data" %% "kots-data-core" % dataVersion
  val dataNet = "io.github.kots-projects.data" %% "kots-data-net" % dataVersion % Test
  val dataPg = "io.github.kots-projects.data" %% "kots-data-pg" % dataVersion % Test

  val jawnParser = "org.typelevel" %% "jawn-parser" % "1.7.0"

  val pluginVersion = "0.1.0"

  /** The plugin SPI, built for whichever platform the project targets. */
  val pluginCore = Def.setting("io.github.kots-projects.plugin" %%% "kots-plugin-core" % pluginVersion)
  val pluginTestkit = "io.github.kots-projects.plugin" %% "kots-plugin-testkit" % pluginVersion % Test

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