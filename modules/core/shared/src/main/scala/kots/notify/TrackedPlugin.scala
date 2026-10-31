package kots.notify

/** What a tracked channel said when it took a message. */
sealed abstract class Submission extends Product with Serializable

object Submission {

  /** The provider took the message and named it. */
  final case class Accepted(provider: Option[ProviderMessageId]) extends Submission

  final case class Rejected(reason: String, kind: RefusalKind) extends Submission

  def outcome(submission: Submission): DeliveryOutcome =
    submission match {
      case Accepted(_)       => DeliveryOutcome.Delivered
      case Rejected(reason, kind) => DeliveryOutcome.Refused(reason, kind)
    }
}

/** A plugin whose provider names each message it accepts, so callbacks can be matched. */
trait TrackedPlugin[F[_]] extends NotificationPlugin[F] {
  def submit(recipient: Recipient, message: RenderedMessage): F[Submission]
}
