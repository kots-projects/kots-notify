package kots.notify

import cats.Monad
import cats.syntax.all._

/** Why a notification was not delivered. */
sealed abstract class NotificationRefusal extends Product with Serializable

object NotificationRefusal {

  final case class NoPluginFor(channel: Channel) extends NotificationRefusal

  final case class Undelivered(channel: Channel, reason: String, kind: RefusalKind) extends NotificationRefusal

  final case class Unrenderable(channel: Channel, reason: String) extends NotificationRefusal
}

/** Where a party is told something, as the booking lifecycle sees it. */
trait NotificationPort[F[_], N] {
  def notify(recipient: Recipient, notification: N): F[Either[NotificationRefusal, DeliveryOutcome]]
}

/** Renders a notification per its locale and hands it to the plugin of the recipient's channel. */
final class Notifier[F[_]: Monad, N](plugins: NotificationPlugins[F], render: N => RenderedMessage)
    extends NotificationPort[F, N] {

  def notify(recipient: Recipient, notification: N): F[Either[NotificationRefusal, DeliveryOutcome]] =
    plugins.of(recipient.channel) match {
      case None => Monad[F].pure(Left(NotificationRefusal.NoPluginFor(recipient.channel)))
      case Some(plugin) =>
        plugin.send(recipient, render(notification)).map {
          case DeliveryOutcome.Delivered => Right(DeliveryOutcome.Delivered)
          case DeliveryOutcome.Refused(reason, kind) =>
            Left(NotificationRefusal.Undelivered(recipient.channel, reason, kind))
        }
    }
}

/** Words each notification from a catalogue template for the recipient's channel, then hands it over. */
final class TemplatedNotifier[F[_]: Monad, N, L](plugins: NotificationPlugins[F], templates: MessageTemplates[L], describe: N => TemplateCall[L])
    extends NotificationPort[F, N] {

  private val delivery = new Notifier[F, RenderedMessage](plugins, identity)

  def notify(recipient: Recipient, notification: N): F[Either[NotificationRefusal, DeliveryOutcome]] =
    templates.render(recipient.channel, describe(notification)) match {
      case Left(refusal)  => Monad[F].pure(Left(NotificationRefusal.Unrenderable(recipient.channel, refusal.reason)))
      case Right(message) => delivery.notify(recipient, message)
    }
}

object Notifier {

  /** A notifier worded from templates by key and locale; a missing text is a refusal. */
  def templated[F[_]: Monad, N, L](plugins: NotificationPlugins[F], templates: MessageTemplates[L])(describe: N => TemplateCall[L]): NotificationPort[F, N] =
    new TemplatedNotifier[F, N, L](plugins, templates, describe)
  def of[F[_]: Monad, N](plugins: NotificationPlugins[F], render: N => RenderedMessage): NotificationPort[F, N] =
    new Notifier[F, N](plugins, render)
}