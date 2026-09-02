package kots.notify.mem

import cats.effect.kernel.{Ref, Sync}
import cats.syntax.all._
import kots.notify._

import java.time.Instant

/** The delivery log held in memory for as long as the process runs. */
final class MemDeliveryLog[F[_]: Sync] private (state: Ref[F, Map[MessageId, DeliveryRecord]]) extends DeliveryLog[F] {

  def sent(record: DeliveryRecord): F[DeliveryRecord] =
    state.modify { records =>
      records.get(record.message) match {
        case Some(known) => (records, known)
        case None        => (records.updated(record.message, record), record)
      }
    }

  def claim(record: DeliveryRecord): F[Option[DeliveryRecord]] =
    state.modify { records =>
      records.get(record.message) match {
        case Some(known) => (records, Some(known))
        case None        => (records.updated(record.message, record), None)
      }
    }

  def attach(id: MessageId, provider: ProviderMessageId): F[DeliveryRecord] =
    state
      .modify { records =>
        records.get(id) match {
          case Some(held) => val next = held.copy(provider = Some(provider)); (records.updated(id, next), Right(next))
          case None       => (records, Left(new IllegalStateException(s"no claim for $id")))
        }
      }
      .rethrow

  def release(id: MessageId): F[Unit] = state.update(_ - id)

  def report(channel: Channel, event: DeliveryEvent, received: Instant): F[Reported] =
    state.modify { records =>
      records.values.find(r => r.channel == channel && r.provider.contains(event.provider)) match {
        case None => (records, Reported.Unmatched)
        case Some(record) =>
          DeliveryLog.advance(record, event, received) match {
            case Some(next) => (records.updated(record.message, next), Reported.Applied(next))
            case None       => (records, Reported.Unchanged(record))
          }
      }
    }

  def message(id: MessageId): F[Option[DeliveryRecord]] = state.get.map(_.get(id))

  def recipient(channel: Channel, address: String): F[List[DeliveryRecord]] =
    state.get.map(_.values.filter(r => r.channel == channel && r.recipient == address).toList.sortBy(r => (r.sentAt, r.message.value)).reverse)
}

object MemDeliveryLog {

  def create[F[_]: Sync]: F[MemDeliveryLog[F]] = Ref.of[F, Map[MessageId, DeliveryRecord]](Map.empty).map(new MemDeliveryLog[F](_))
}
