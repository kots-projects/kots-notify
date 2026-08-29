package kots.notify.twilio

import cats.Monad
import cats.syntax.all._
import kots.notify._

import java.net.URLDecoder
import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.Base64

/** The status callback Twilio posts to a message's callback url, read against its documented contract. */
object TwilioStatusCallback {

  /** Whether `signature` is the one Twilio makes: HMAC-SHA1 of the url and the sorted fields, base64. */
  def authentic(authToken: String, url: String, fields: List[(String, String)], signature: String): Boolean =
    authToken.nonEmpty && {
      val signed = url + fields.sorted.map { case (name, value) => name + value }.mkString
      val expected = Base64.getEncoder.encode(Hmac.sha1(authToken.getBytes(StandardCharsets.UTF_8), signed.getBytes(StandardCharsets.UTF_8)))
      Hmac.same(expected, signature.trim.getBytes(StandardCharsets.UTF_8))
    }

  /** The fields of a url-encoded body, in order. */
  def fields(body: String): Either[String, List[(String, String)]] =
    body.split('&').toList.filter(_.nonEmpty).traverse { pair =>
      val at = pair.indexOf('=')
      val (name, value) = if (at < 0) (pair, "") else (pair.take(at), pair.drop(at + 1))
      Either.catchOnly[IllegalArgumentException]((decode(name), decode(value))).leftMap(_ => "fields are not url-encoded")
    }

  /** The state a status stands for: none for a status that is not yet a state change. */
  def event(fields: List[(String, String)]): Either[String, Option[DeliveryEvent]] = {
    val byName = fields.toMap
    for {
      sid <- byName.get("MessageSid").orElse(byName.get("SmsSid")).toRight("no MessageSid")
      provider <- ProviderMessageId.parse(sid)
      status <- byName.get("MessageStatus").orElse(byName.get("SmsStatus")).toRight("no MessageStatus")
      state <- status match {
        case "queued" | "accepted" | "scheduled" | "sending" | "canceled" => Right(None)
        case "sent"                                                      => Right(Some(DeliveryState.Sent))
        case "delivered"                                                 => Right(Some(DeliveryState.Delivered))
        case "read"                                                      => Right(Some(DeliveryState.Opened))
        case "undelivered" | "failed"                                    => Right(Some(DeliveryState.Bounced))
        case other                                                       => Left(s"unknown MessageStatus: ${other.take(32)}")
      }
    } yield state.map(DeliveryEvent(provider, _, None, byName.get("ErrorCode").filter(_.nonEmpty).map(code => s"twilio error $code")))
  }

  /** Verifies the request and logs the state it carries; `url` is the one Twilio was given. */
  def record[F[_]: Monad](log: DeliveryLog[F], authToken: String, url: String, body: String, signature: String, now: Instant): F[CallbackOutcome] =
    fields(body) match {
      case Left(reason) => Monad[F].pure(CallbackOutcome.Malformed(reason))
      case Right(parsed) if !authentic(authToken, url, parsed, signature) => Monad[F].pure(CallbackOutcome.Forged)
      case Right(parsed) =>
        event(parsed) match {
          case Left(reason)       => Monad[F].pure(CallbackOutcome.Malformed(reason))
          case Right(None)        => Monad[F].pure(CallbackOutcome.Recorded(Nil))
          case Right(Some(event)) => log.report(Channel.Sms, event, now).map(r => CallbackOutcome.Recorded(List(r)))
        }
    }

  private def decode(raw: String): String = URLDecoder.decode(raw, StandardCharsets.UTF_8)
}
