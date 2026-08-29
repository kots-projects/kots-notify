package kots.notify

import java.time.Instant

/** The caller's name for one message sent; it keys the delivery log. */
final class MessageId private (val value: String) extends AnyVal {
  override def toString: String = value
}

object MessageId {

  def parse(raw: String): Either[String, MessageId] = Ids.check("message id", raw).map(new MessageId(_))
}

/** The name a provider gives a message it accepted, as its callbacks quote it. */
final class ProviderMessageId private (val value: String) extends AnyVal {
  override def toString: String = value
}

object ProviderMessageId {

  def parse(raw: String): Either[String, ProviderMessageId] = Ids.check("provider message id", raw).map(new ProviderMessageId(_))
}

private object Ids {

  def check(what: String, raw: String): Either[String, String] =
    if (raw.isEmpty || raw.length > 256 || raw.exists(c => c.isControl || c.isWhitespace)) Left(s"not a $what: ${raw.take(32)}")
    else Right(raw)
}

/** How far a message got; a state replaces another only when it ranks higher. */
sealed abstract class DeliveryState(val name: String, val rank: Int) extends Product with Serializable {
  final override def toString: String = name
}

object DeliveryState {

  case object Sent extends DeliveryState("sent", 0)

  case object Bounced extends DeliveryState("bounced", 1)

  case object Delivered extends DeliveryState("delivered", 1)

  case object Opened extends DeliveryState("opened", 2)

  val all: List[DeliveryState] = List(Sent, Bounced, Delivered, Opened)

  def parse(name: String): Either[String, DeliveryState] = all.find(_.name == name).toRight(s"not a delivery state: $name")
}

/** What the log holds of one message. */
final case class DeliveryRecord(
    message: MessageId,
    channel: Channel,
    recipient: String,
    provider: Option[ProviderMessageId],
    state: DeliveryState,
    reason: Option[String],
    sentAt: Instant,
    updatedAt: Instant,
)

/** What a provider callback says of one message; the time is the provider's, when it gives one. */
final case class DeliveryEvent(provider: ProviderMessageId, state: DeliveryState, at: Option[Instant], reason: Option[String])

/** What the log did with an event. */
sealed abstract class Reported extends Product with Serializable

object Reported {

  /** The record moved to a higher state. */
  final case class Applied(record: DeliveryRecord) extends Reported

  /** The record kept its state: a duplicate, or an event that ranks no higher. */
  final case class Unchanged(record: DeliveryRecord) extends Reported

  /** No message of the channel carries that provider id. */
  case object Unmatched extends Reported
}

/** What a callback endpoint did with a provider's request. */
sealed abstract class CallbackOutcome extends Product with Serializable

object CallbackOutcome {

  /** The signature did not verify; nothing was read from the body. */
  case object Forged extends CallbackOutcome

  /** The signature verified but the body is not a status the adapter reads. */
  final case class Malformed(reason: String) extends CallbackOutcome

  /** Every status of the request went to the log; none is a state change when `results` is empty. */
  final case class Recorded(results: List[Reported]) extends CallbackOutcome {

    /** Whether a status named a message the log does not hold yet, so the provider should retry. */
    def retry: Boolean = results.contains(Reported.Unmatched)
  }
}
