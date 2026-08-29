package kots.notify

import cats.syntax.all._
import kots.i18n.{Catalogue, Template}

/** The name of a template: lower case letters, digits and underscores, led by a letter. */
final class TemplateKey private (val value: String) extends AnyVal {
  override def toString: String = value
}

object TemplateKey {

  def parse(raw: String): Either[String, TemplateKey] =
    Either.cond(raw.matches("[a-z][a-z0-9_]{0,63}"), new TemplateKey(raw), s"not a template key: $raw")
}

/** The template to render, the locale to word it in and the values of its placeholders. */
final case class TemplateCall[L](key: TemplateKey, locale: L, arguments: Map[String, String])

/** Why a template was not rendered. */
sealed abstract class TemplateRefusal(val reason: String) extends Product with Serializable

object TemplateRefusal {

  final case class Absent(key: TemplateKey, locale: String, part: String)
      extends TemplateRefusal(s"no text for ${key.value}.$part in locale $locale")

  final case class Unfilled(key: TemplateKey, locale: String, names: List[String])
      extends TemplateRefusal(s"template ${key.value} in locale $locale lacks values for ${names.mkString(", ")}")
}

/** Templates read from a catalogue, one text per part and locale, rendered by key and locale. */
final class MessageTemplates[L] private (catalogue: Catalogue[L], tag: L => String) {

  /** The message of a template in the form the channel takes; a missing text or value is refused. */
  def render(channel: Channel, call: TemplateCall[L]): Either[TemplateRefusal, RenderedMessage] = {
    val form = channel.form
    form.parts.traverse(part => fill(call, part)).map { texts =>
      form match {
        case TemplateForm.Mail     => RenderedMessage(texts.head.filled, texts(1).filled)
        case TemplateForm.Short    => RenderedMessage("", texts.head.filled)
        case TemplateForm.Approved =>
          val approved = texts.head
          val reference = TemplateReference(call.key.value, tag(call.locale).replace('-', '_'), approved.order.map(call.arguments))
          RenderedMessage("", approved.filled, template = Some(reference))
      }
    }
  }

  /** What stops a template from rendering for the channel in any of the locales. */
  def check(channel: Channel, key: TemplateKey, locales: List[L]): List[TemplateRefusal] =
    locales.flatMap { locale =>
      channel.form.parts.flatMap(part => text(key, locale, part).swap.toOption)
    }

  private def text(key: TemplateKey, locale: L, part: String): Either[TemplateRefusal, String] =
    catalogue.text(locale, s"${key.value}.$part").toRight(TemplateRefusal.Absent(key, tag(locale), part))

  private def fill(call: TemplateCall[L], part: String): Either[TemplateRefusal, MessageTemplates.Text] =
    text(call.key, call.locale, part).flatMap { raw =>
      val order = MessageTemplates.ordered(raw)
      val lacking = order.filterNot(call.arguments.contains)
      if (lacking.nonEmpty) Left(TemplateRefusal.Unfilled(call.key, tag(call.locale), lacking))
      else Right(MessageTemplates.Text(Template.fill(raw, call.arguments), order))
    }
}

object MessageTemplates {

  def of[L](catalogue: Catalogue[L])(tag: L => String): MessageTemplates[L] = new MessageTemplates(catalogue, tag)

  final case class Text(filled: String, order: List[String])

  private val Named = "\\{([a-z]+)\\}".r

  private[notify] def ordered(text: String): List[String] = Named.findAllMatchIn(text).map(_.group(1)).toList.distinct
}
