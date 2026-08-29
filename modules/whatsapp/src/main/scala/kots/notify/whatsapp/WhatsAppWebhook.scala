package kots.notify.whatsapp

import cats.Monad
import cats.syntax.all._
import io.circe.{ACursor, Json, parser}
import kots.notify._

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.HexFormat

/** The webhook of the WhatsApp Cloud API: its handshake, its signature and its status updates. */
object WhatsAppWebhook {

  /** The challenge to answer a subscription request with, when the verify token is the configured one. */
  def handshake(verifyToken: String, mode: String, token: String, challenge: String): Option[String] =
    Some(challenge).filter(_ => verifyToken.nonEmpty && mode == "subscribe" && Hmac.same(verifyToken.getBytes(StandardCharsets.UTF_8), token.getBytes(StandardCharsets.UTF_8)))

  /** Whether the `X-Hub-Signature-256` header is `sha256=` and the app secret's HMAC-SHA256 of the raw body. */
  def authentic(appSecret: String, body: Array[Byte], header: String): Boolean =
    appSecret.nonEmpty && {
      val expected = "sha256=" + HexFormat.of().formatHex(Hmac.sha256(appSecret.getBytes(StandardCharsets.UTF_8), body))
      Hmac.same(expected.getBytes(StandardCharsets.UTF_8), header.trim.toLowerCase.getBytes(StandardCharsets.UTF_8))
    }

  /** The state changes of every status update in a notification; other kinds of change are skipped. */
  def events(body: String): Either[String, List[DeliveryEvent]] =
    parser.parse(body).leftMap(_ => "body is not json").flatMap { json =>
      val statuses = json.hcursor.downField("entry").values.toList.flatten.flatMap { entry =>
        entry.hcursor.downField("changes").values.toList.flatten.flatMap(_.hcursor.downField("value").downField("statuses").values.toList.flatten)
      }
      statuses.traverse(status(_)).map(_.flatten)
    }

  /** Verifies the request against the raw body, then logs the states it carries. */
  def record[F[_]: Monad](log: DeliveryLog[F], appSecret: String, body: Array[Byte], header: String, now: Instant): F[CallbackOutcome] =
    if (!authentic(appSecret, body, header)) Monad[F].pure(CallbackOutcome.Forged)
    else
      events(new String(body, StandardCharsets.UTF_8)) match {
        case Left(reason)  => Monad[F].pure(CallbackOutcome.Malformed(reason))
        case Right(events) => events.traverse(log.report(WhatsAppChannel, _, now)).map(CallbackOutcome.Recorded(_))
      }

  private def status(json: Json): Either[String, Option[DeliveryEvent]] = {
    val cursor = json.hcursor
    for {
      id <- cursor.get[String]("id").leftMap(_ => "status has no id")
      provider <- ProviderMessageId.parse(id)
      name <- cursor.get[String]("status").leftMap(_ => "status has no status")
      at = cursor.get[String]("timestamp").toOption.flatMap(_.toLongOption).filter(s => s >= 0 && s <= 4102444800L).map(Instant.ofEpochSecond)
      state <- name match {
        case "sent"      => Right(Some(DeliveryState.Sent))
        case "delivered" => Right(Some(DeliveryState.Delivered))
        case "read"      => Right(Some(DeliveryState.Opened))
        case "failed"    => Right(Some(DeliveryState.Bounced))
        case _           => Right(None)
      }
    } yield state.map(DeliveryEvent(provider, _, at, failure(cursor.downField("errors"))))
  }

  private def failure(errors: ACursor): Option[String] =
    errors.downArray.get[Int]("code").toOption.map(code => s"whatsapp error $code")
}
