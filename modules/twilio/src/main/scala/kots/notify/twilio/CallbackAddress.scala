package kots.notify.twilio

import kots.http.Address

/** Where the provider posts the states of a message: absolute https. */
final class CallbackAddress private (val value: String) extends AnyVal {
  override def toString: String = value
}

object CallbackAddress {

  val MaxLength: Int = 2048

  /** Why a text is no callback address. */
  sealed abstract class Refusal extends Product with Serializable

  object Refusal {
    case object TooLong extends Refusal
    case object NotAddress extends Refusal
    case object NotHttps extends Refusal
    case object Credentials extends Refusal
  }

  /** The address, when it is absolute https with a host and no login. */
  def parse(raw: String): Either[Refusal, CallbackAddress] =
    if (raw.length > MaxLength) Left(Refusal.TooLong)
    else
      Address.of(raw) match {
        case Left(_)                                        => Left(Refusal.NotAddress)
        case Right(found) if found.uri.getScheme != "https" => Left(Refusal.NotHttps)
        case Right(found) if found.userInfo.nonEmpty        => Left(Refusal.Credentials)
        case Right(_)                                       => Right(new CallbackAddress(raw))
      }
}
