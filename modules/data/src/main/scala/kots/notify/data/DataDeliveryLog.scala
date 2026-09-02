package kots.notify.data

import cats.effect.kernel.MonadCancelThrow
import cats.syntax.all._
import kots.data.{Database, Decoder, Fragment, Session, Value}
import kots.notify._

import java.time.Instant
import java.time.temporal.ChronoUnit

/** The delivery log in PostgreSQL: one row per message, advanced by one conditional update. */
final class DataDeliveryLog[F[_]](database: Database[F], table: DeliveryTable = DeliveryTable.Default)(implicit F: MonadCancelThrow[F]) extends DeliveryLog[F] {

  import DataDeliveryLog._

  def sent(record: DeliveryRecord): F[DeliveryRecord] =
    database.session.use { session =>
      session.execute(insert(record)) *>
        session.query(select(sql("message_id = ") |+| text(record.message.value)))(decoder).flatMap(_.headOption.liftTo[F](new IllegalStateException("the row just written is gone")))
    }

  def claim(record: DeliveryRecord): F[Option[DeliveryRecord]] =
    database.session.use { session =>
      session.query(insert(record) |+| sql(s" RETURNING $Columns"))(decoder).flatMap {
        case _ :: _ => F.pure(Option.empty[DeliveryRecord])
        case Nil =>
          session.query(select(sql("message_id = ") |+| text(record.message.value)))(decoder).flatMap(_.headOption.liftTo[F](new IllegalStateException("the claim is gone"))).map(Some(_))
      }
    }

  def attach(id: MessageId, provider: ProviderMessageId): F[DeliveryRecord] =
    database.session.use(
      _.query(sql(s"UPDATE ${table.name} SET provider_id = ") |+| text(provider.value) |+| sql(" WHERE message_id = ") |+| text(id.value) |+| sql(s" RETURNING $Columns"))(decoder)
        .flatMap(_.headOption.liftTo[F](new IllegalStateException(s"no claim for $id"))),
    )

  def release(id: MessageId): F[Unit] =
    database.session.use(_.execute(sql(s"DELETE FROM ${table.name} WHERE message_id = ") |+| text(id.value)).void)

  def report(channel: Channel, event: DeliveryEvent, received: Instant): F[Reported] =
    database.session.use { session =>
      session.query(advance(channel, event, received))(decoder).flatMap {
        case row :: _ => F.pure[Reported](Reported.Applied(row))
        case Nil      => existing(session, channel, event.provider).map(_.fold[Reported](Reported.Unmatched)(Reported.Unchanged(_)))
      }
    }

  def message(id: MessageId): F[Option[DeliveryRecord]] =
    database.session.use(_.query(select(sql("message_id = ") |+| text(id.value)))(decoder).map(_.headOption))

  def recipient(channel: Channel, address: String): F[List[DeliveryRecord]] =
    database.session.use(
      _.query(select(sql("channel = ") |+| text(channel.name) |+| sql(" AND recipient = ") |+| text(address) |+| sql(" ORDER BY sent_at DESC, message_id DESC")))(decoder),
    )

  private def existing(session: Session[F], channel: Channel, provider: ProviderMessageId): F[Option[DeliveryRecord]] =
    session.query(select(sql("channel = ") |+| text(channel.name) |+| sql(" AND provider_id = ") |+| text(provider.value)))(decoder).map(_.headOption)

  private def select(where: Fragment): Fragment = sql(s"SELECT $Columns FROM ${table.name} WHERE ") |+| where

  private def insert(record: DeliveryRecord): Fragment =
    sql(s"INSERT INTO ${table.name} (message_id, channel, recipient, provider_id, state, reason, sent_at, updated_at) VALUES (") |+|
      List(
        text(record.message.value),
        text(record.channel.name),
        text(record.recipient),
        optional(record.provider.map(_.value)),
        text(record.state.name),
        optional(record.reason),
        Fragment.value(Value.Instant(micros(record.sentAt))),
        Fragment.value(Value.Instant(micros(record.updatedAt))),
      ).intercalate(sql(", ")) |+| sql(") ON CONFLICT (message_id) DO NOTHING")

  private def advance(channel: Channel, event: DeliveryEvent, received: Instant): Fragment =
    sql(s"UPDATE ${table.name} SET state = ") |+| text(event.state.name) |+| sql(", reason = ") |+| optional(event.reason) |+|
      sql(", updated_at = ") |+| Fragment.value(Value.Instant(micros(event.at.getOrElse(received)))) |+| sql(" WHERE channel = ") |+| text(channel.name) |+|
      sql(" AND provider_id = ") |+| text(event.provider.value) |+| sql(" AND (CASE state WHEN 'sent' THEN 0 WHEN 'opened' THEN 2 ELSE 1 END) < ") |+|
      Fragment.value(Value.Int32(event.state.rank)) |+| sql(s" RETURNING $Columns")
}

object DataDeliveryLog {

  private val Columns = "message_id, channel, recipient, provider_id, state, reason, sent_at, updated_at"

  private def micros(at: Instant): Instant = at.truncatedTo(ChronoUnit.MICROS)

  private def sql(text: String): Fragment = Fragment.sql(text)

  private def text(value: String): Fragment = Fragment.value(Value.Text(value))

  private def optional(value: Option[String]): Fragment = Fragment.value(value.fold[Value](Value.Null)(Value.Text(_)))

  private val decoder: Decoder[DeliveryRecord] =
    (
      Decoder[String].emap(MessageId.parse),
      Decoder[String].emap(Channel.named),
      Decoder[String],
      Decoder[Option[String]].emap(_.traverse(ProviderMessageId.parse)),
      Decoder[String].emap(DeliveryState.parse),
      Decoder[Option[String]],
      Decoder[Instant],
      Decoder[Instant],
    ).mapN(DeliveryRecord(_, _, _, _, _, _, _, _))
}
