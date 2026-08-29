package kots.notify

import cats.Monad
import cats.effect.kernel.Clock
import cats.syntax.all._

import java.time.Instant

/** Sends each message once and logs it as sent, with the provider's name for it when it gives one. */
final class TrackingNotifier[F[_]: Monad: Clock, N](
    plugins: NotificationPlugins[F],
    render: (Channel, N) => Either[String, RenderedMessage],
    log: DeliveryLog[F],
) {

  def notify(id: MessageId, recipient: Recipient, notification: N): F[Either[NotificationRefusal, DeliveryRecord]] =
    log.message(id).flatMap {
      case Some(known) => Monad[F].pure(Right(known))
      case None =>
        (plugins.of(recipient.channel), render(recipient.channel, notification)) match {
          case (None, _)            => Monad[F].pure(Left(NotificationRefusal.NoPluginFor(recipient.channel)))
          case (_, Left(reason))    => Monad[F].pure(Left(NotificationRefusal.Unrenderable(recipient.channel, reason)))
          case (Some(plugin), Right(message)) =>
            submission(plugin, recipient, message).flatMap {
              case Submission.Rejected(reason) => Monad[F].pure(Left(NotificationRefusal.Undelivered(recipient.channel, reason)))
              case Submission.Accepted(provider) =>
                Clock[F].realTime.map(d => Instant.ofEpochMilli(d.toMillis)).flatMap { now =>
                  log.sent(DeliveryRecord(id, recipient.channel, recipient.address, provider, DeliveryState.Sent, None, now, now)).map(Right(_))
                }
            }
        }
    }

  private def submission(plugin: NotificationPlugin[F], recipient: Recipient, message: RenderedMessage): F[Submission] =
    plugin match {
      case tracked: TrackedPlugin[F @unchecked] => tracked.submit(recipient, message)
      case plain =>
        plain.send(recipient, message).map {
          case DeliveryOutcome.Delivered       => Submission.Accepted(None)
          case DeliveryOutcome.Refused(reason) => Submission.Rejected(reason)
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
