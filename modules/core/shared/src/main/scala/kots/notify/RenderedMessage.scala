package kots.notify

/** A provider approved template to send by name, in a language, with ordered parameters. */
final case class TemplateReference(name: String, language: String, parameters: List[String])

/** A message after translation: a heading for channels that carry one, the text, and what it attaches. */
final case class RenderedMessage(subject: String, body: String, calendar: Option[String] = None, template: Option[TemplateReference] = None)

/** What a channel said about one notification. */
sealed abstract class DeliveryOutcome extends Product with Serializable

object DeliveryOutcome {

  case object Delivered extends DeliveryOutcome

  final case class Refused(reason: String, kind: RefusalKind) extends DeliveryOutcome
}
