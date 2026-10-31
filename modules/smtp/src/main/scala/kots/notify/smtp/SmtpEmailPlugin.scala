package kots.notify.smtp

import cats.effect.IO
import cats.syntax.all._
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RefusalKind, RenderedMessage}

/** Email over SMTP, one conversation per message. */
final class SmtpEmailPlugin(config: SmtpConfig) extends NotificationPlugin[IO] {

  private val sender: Either[String, Recipient] = Recipient.email(config.from)

  def channel: Channel = Channel.Email

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    sender.fold(
      reason => IO.pure(DeliveryOutcome.Refused(s"smtp sender is not an address: $reason", RefusalKind.Local)),
      from => deliver(SmtpEnvelope(from.address, recipient.address, config.client, config.attachment), message),
    )

  private def deliver(envelope: SmtpEnvelope, message: RenderedMessage): IO[DeliveryOutcome] =
    SmtpConversation
      .open(config)
      .use { wire =>
        SmtpConversation.envelope(envelope.from, envelope.recipient).traverse_(wire.step) *>
          SmtpEmailPlugin.stamp.flatMap(stamp => wire.write(SmtpMail.lines(envelope, message, stamp))) *>
          wire.expect(SmtpCode.Ok, RefusalKind.Remote)
      }
      .attempt
      .map(_.fold(SmtpEmailPlugin.refusal, _ => DeliveryOutcome.Delivered))
}

private object SmtpEmailPlugin {

  private val stamp: IO[SmtpStamp] = (IO.realTimeInstant, IO.randomUUID, IO.randomUUID).mapN(SmtpStamp.apply)

  private def refusal(error: Throwable): DeliveryOutcome =
    error match {
      case failure: SmtpFailure if failure.kind != RefusalKind.Unreachable =>
        DeliveryOutcome.Refused(s"smtp refused the message: ${failure.reason}", failure.kind)
      case other => DeliveryOutcome.Refused(s"smtp transport failed: ${other.getMessage}", RefusalKind.Unreachable)
    }
}
