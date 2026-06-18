package kots.notify.smtp

import cats.effect.IO
import cats.syntax.all._
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RenderedMessage}

/** Email over SMTP, one conversation per message. */
final class SmtpEmailPlugin(config: SmtpConfig) extends NotificationPlugin[IO] {

  private val sender: Either[String, Recipient] = Recipient.email(config.from)

  def channel: Channel = Channel.Email

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    sender.fold(
      reason => IO.pure(DeliveryOutcome.Refused(s"smtp sender is not an address: $reason")),
      from => deliver(SmtpEnvelope(from.address, recipient.address, config.client, config.attachment), message),
    )

  private def deliver(envelope: SmtpEnvelope, message: RenderedMessage): IO[DeliveryOutcome] =
    SmtpConversation
      .open(config)
      .use { wire =>
        SmtpConversation.envelope(envelope.from, envelope.recipient).traverse_(wire.step) *>
          SmtpEmailPlugin.stamp.flatMap(stamp => wire.write(SmtpMail.lines(envelope, message, stamp))) *>
          wire.expect(SmtpCode.Ok)
      }
      .attempt
      .map(_.fold(SmtpEmailPlugin.refusal, _ => DeliveryOutcome.Delivered))
}

private object SmtpEmailPlugin {

  private val stamp: IO[SmtpStamp] = (IO.realTimeInstant, IO.randomUUID, IO.randomUUID).mapN(SmtpStamp.apply)

  private def refusal(error: Throwable): DeliveryOutcome =
    DeliveryOutcome.Refused(error match {
      case transport: java.io.IOException => s"smtp transport failed: ${transport.getMessage}"
      case SmtpFailure.Closed            => s"smtp transport failed: ${SmtpFailure.Closed.reason}"
      case garbled: SmtpFailure.Garbled  => s"smtp transport failed: ${garbled.reason}"
      case failure: SmtpFailure          => s"smtp refused the message: ${failure.reason}"
      case other                         => s"smtp failed: ${other.getMessage}"
    })
}
