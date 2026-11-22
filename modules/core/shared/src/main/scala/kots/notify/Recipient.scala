package kots.notify

/** Where a notification is delivered, parsed so an unusable address never reaches an adapter. */
final case class Recipient private (channel: Channel, address: String)

object Recipient {

  def email(raw: String): Either[String, Recipient] = {
    val address = raw.trim
    if (address.isEmpty) Left("email recipient is empty")
    else if (!address.contains("@")) Left(s"email recipient has no @: $raw")
    else if (address.startsWith("@") || address.endsWith("@")) Left(s"email recipient has an empty local part or domain: $raw")
    else if (address.exists(c => c.isWhitespace || c.isControl || c == '<' || c == '>')) Left(s"email recipient carries a space, control or bracket: $raw")
    else Right(Recipient(Channel.Email, address))
  }

  def sms(raw: String): Either[String, Recipient] = {
    val trimmed = raw.trim
    val usable = (c: Char) => (c >= '0' && c <= '9') || c == ' ' || c == '-'
    if (!trimmed.startsWith("+")) Left(s"sms recipient has no country code: $raw")
    else if (trimmed.tail.exists(c => !usable(c))) Left(s"sms recipient carries an unusable character: $raw")
    else {
      val address = trimmed.filter(c => c == '+' || (c >= '0' && c <= '9'))
      if (address.length <= 1) Left(s"sms recipient carries no digits: $raw")
      else Right(Recipient(Channel.Sms, address))
    }
  }

  def slack(raw: String): Either[String, Recipient] = {
    val address = raw.trim
    if (address.isEmpty) Left("slack recipient is empty")
    else Right(Recipient(Channel.Slack, address))
  }

  def telegram(raw: String): Either[String, Recipient] = {
    val address = raw.trim
    if (address.isEmpty) Left("telegram recipient is empty")
    else if (!address.matches("[0-9]+")) Left(s"telegram recipient is not a chat id: $raw")
    else Right(Recipient(Channel.Telegram, address))
  }

  /** The address a plugin of that channel would accept, parsed by that channel's own rule. */
  def parse(channel: Channel, raw: String): Either[String, Recipient] =
    channel match {
      case Channel.Email    => email(raw)
      case Channel.Sms      => sms(raw)
      case Channel.Slack    => slack(raw)
      case Channel.Telegram => telegram(raw)
    }
}