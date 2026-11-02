package kots.notify.telegram

import kots.notify.Hmac

import java.nio.charset.StandardCharsets

/** The secret a webhook is registered with; never shown as text. */
final class SecretToken private (bytes: Array[Byte]) {

  import SecretToken.Refusal

  /** Whether the header value is this secret, compared in constant time. */
  def check(header: Option[String]): Either[Refusal, Unit] =
    header match {
      case None                                                => Left(Refusal.Absent)
      case Some(value) if value.isEmpty                        => Left(Refusal.Empty)
      case Some(value) if value.length > SecretToken.MaxLength => Left(Refusal.TooLong)
      case Some(value) => Either.cond(Hmac.same(bytes, value.getBytes(StandardCharsets.UTF_8)), (), Refusal.Wrong)
    }

  override def toString: String = "SecretToken(***)"
}

object SecretToken {

  val Header: String = "X-Telegram-Bot-Api-Secret-Token"

  val MaxLength: Int = 256

  /** Why a header value is not the secret. */
  sealed abstract class Refusal extends Product with Serializable

  object Refusal {
    case object Absent extends Refusal
    case object Empty extends Refusal
    case object TooLong extends Refusal
    case object Wrong extends Refusal
  }

  /** The secret, when it is 1 to 256 of A-Z a-z 0-9 _ and -. */
  def parse(raw: String): Either[String, SecretToken] =
    if (raw.nonEmpty && raw.length <= MaxLength && raw.forall(Grammar.token)) Right(new SecretToken(raw.getBytes(StandardCharsets.UTF_8)))
    else Left("a secret token is 1 to 256 of A-Z a-z 0-9 _ and -")
}
