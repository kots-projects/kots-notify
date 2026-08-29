package kots.notify

import kots.i18n.{Catalogue, Locales}

sealed abstract class Spoken(val tag: String)

object Spoken {

  case object En extends Spoken("en")

  case object EsMx extends Spoken("es-MX")

  case object Fr extends Spoken("fr")

  val locales: Locales[Spoken] = Locales.of[Spoken](En, EsMx)(_.tag).fold(sys.error, identity)

  private val files = Map(
    "en" ->
      """{"invite.subject": "You are invited, {guest}", "invite.body": "Hello {guest}, join us on {date}. {guest}, reply soon.",
        |"invite.short": "{guest}: party on {date}", "invite.approved": "Hi {guest}, party on {date}",
        |"bare.short": "no placeholders", "bare.subject": "s", "bare.body": "b", "bare.approved": "a"}""".stripMargin,
    "es-MX" ->
      """{"invite.subject": "Estas invitado, {guest}", "invite.body": "Hola {guest}, te esperamos el {date}. {guest}, responde pronto.",
        |"invite.short": "{guest}: fiesta el {date}", "invite.approved": "Hola {guest}, fiesta el {date}",
        |"bare.short": "sin variables", "bare.subject": "s", "bare.body": "b", "bare.approved": "a"}""".stripMargin,
  )

  val catalogue: Catalogue[Spoken] = Catalogue.load(locales)(_.tag)(files.get).fold(problems => sys.error(problems.toString), identity)

  val templates: MessageTemplates[Spoken] = MessageTemplates.of(catalogue)(_.tag)
}
