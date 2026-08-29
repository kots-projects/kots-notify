package kots.notify

/** The parts a template has for a channel, each a key of the catalogue. */
sealed abstract class TemplateForm(val parts: List[String]) extends Product with Serializable

object TemplateForm {

  /** A subject and a body, for a mailbox. */
  case object Mail extends TemplateForm(List("subject", "body"))

  /** One short text, for chat and text message channels. */
  case object Short extends TemplateForm(List("short"))

  /** The wording of a template the provider approved, its placeholders sent as parameters. */
  case object Approved extends TemplateForm(List("approved"))
}
