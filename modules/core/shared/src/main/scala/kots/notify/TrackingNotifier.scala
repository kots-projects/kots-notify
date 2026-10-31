package kots.notify

import cats.Monad
import cats.effect.kernel.Clock
import cats.syntax.all._

import java.time.Instant

/** Where a message of a given id is told once, as the reminder sweep sees it. */
trait TrackedNotificationPort[F[_], N] {
  def notify(id: MessageId, recipient: Recipient, notification: N): F[Either[NotificationRefusal, DeliveryRecord]]
}

/** Sends each message once and logs it as sent, with the provider's name for it when it gives one. */
final class TrackingNotifier[F[_]: Monad: Clock, N](
    plugins: NotificationPlugins[F],
    render: (Channel, N) => Either[String, RenderedMessage],
    log: DeliveryLog[F],
) extends TrackedNotificationPort[F, N] {

  def notify(id: MessageId, recipient: Recipient, notification: N): F[Either[NotificationRefusal, DeliveryRecord]] =
    log.message(id).flatMap {
      case Some(known) => Monad[F].pure(Right(known))
      case None =>
        (plugins.of(recipient.channel), render(recipient.channel, notification)) match {
          case (None, _)            => Monad[F].pure(Left(NotificationRefusal.NoPluginFor(recipient.channel)))
          case (_, Left(reason))    => Monad[F].pure(Left(NotificationRefusal.Unrenderable(recipient.channel, reason)))
          case (Some(plugin), Right(message)) => claimAndSend(id, recipient, plugin, message)
        }
    }

  private def claimAndSend(id: MessageId, recipient: Recipient, plugin: NotificationPlugin[F], message: RenderedMessage): F[Either[NotificationRefusal, DeliveryRecord]] =
    Clock[F].realTime.map(d => Instant.ofEpochMilli(d.toMillis)).flatMap { now =>
      val claimed = DeliveryRecord(id, recipient.channel, recipient.address, None, DeliveryState.Sent, None, now, now)
      log.claim(claimed).flatMap {
        case Some(known) => Monad[F].pure(Right(known))
        case None =>
          submission(plugin, recipient, message).flatMap {
            case Submission.Rejected(reason, kind) =>
              log.release(id).as(Left(NotificationRefusal.Undelivered(recipient.channel, reason, kind)))
            case Submission.Accepted(None)           => Monad[F].pure(Right(claimed))
            case Submission.Accepted(Some(provider)) => log.attach(id, provider).map(Right(_))
          }
      }
    }

  private def submission(plugin: NotificationPlugin[F], recipient: Recipient, message: RenderedMessage): F[Submission] =
    plugin match {
      case tracked: TrackedPlugin[F @unchecked] => tracked.submit(recipient, message)
      case plain =>
        plain.send(recipient, message).map {
          case DeliveryOutcome.Delivered       => Submission.Accepted(None)
          case DeliveryOutcome.Refused(reason, kind) => Submission.Rejected(reason, kind)
        }
    }
}

object TrackingNotifier {

  /** A tracking notifier whose wording comes from templates by key and locale. */
  def templated[F[_]: Monad: Clock, N, L](plugins: NotificationPlugins[F], templates: MessageTemplates[L], log: DeliveryLog[F])(
      describe: N => TemplateCall[L],
  ): TrackingNotifier[F, N] =
    new TrackingNotifier[F, N](plugins, (channel, n) => templates.render(channel, describe(n)).leftMap(_.reason), log)
}
