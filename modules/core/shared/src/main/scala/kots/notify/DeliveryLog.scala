package kots.notify

import java.time.Instant

/** The delivery log: one record per message, its state only ever moving up. */
trait DeliveryLog[F[_]] {

  /** Keeps the record of a message just sent; a message already logged keeps its record. */
  def sent(record: DeliveryRecord): F[DeliveryRecord]

  /** Reserves the message before its send; none when claimed, else the record already held. */
  def claim(record: DeliveryRecord): F[Option[DeliveryRecord]]

  /** Gives a claimed message the provider id its send answered with. */
  def attach(id: MessageId, provider: ProviderMessageId): F[DeliveryRecord]

  /** Drops the claim of a message whose send was refused. */
  def release(id: MessageId): F[Unit]

  /** Moves the record named by the event to a higher state; a callback seen twice changes nothing. */
  def report(channel: Channel, event: DeliveryEvent, received: Instant): F[Reported]

  def message(id: MessageId): F[Option[DeliveryRecord]]

  /** The messages sent to one address on a channel, the latest first. */
  def recipient(channel: Channel, address: String): F[List[DeliveryRecord]]
}

object DeliveryLog {

  /** The record after an event, when the event ranks above the record's state. */
  def advance(record: DeliveryRecord, event: DeliveryEvent, received: Instant): Option[DeliveryRecord] =
    if (event.state.rank > record.state.rank)
      Some(record.copy(state = event.state, reason = event.reason, updatedAt = event.at.getOrElse(received)))
    else None
}
