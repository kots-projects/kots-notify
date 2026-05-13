package kots.notify

import cats.Monad
import cats.syntax.all._

/** Why a notification was not delivered. */
sealed abstract class NotificationRefusal extends Product with Serializable

object NotificationRefusal {

  final case class NoPluginFor(channel: Channel) extends NotificationRefusal

  final case class Undelivered(channel: Channel, reason: String) extends NotificationRefusal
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
          case DeliveryOutcome.Refused(reason) =>
            Left(NotificationRefusal.Undelivered(recipient.channel, reason))
        }
    }
}

object Notifier {
  def of[F[_]: Monad, N](plugins: NotificationPlugins[F], render: N => RenderedMessage): NotificationPort[F, N] =
    new Notifier[F, N](plugins, render)
}