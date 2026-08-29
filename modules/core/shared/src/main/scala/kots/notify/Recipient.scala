package kots.notify

/** Where a notification is delivered, parsed so an unusable address never reaches an adapter. */
final case class Recipient private (channel: Channel, address: String)

object Recipient {

  def email(raw: String): Either[String, Recipient] = parse(Channel.Email, raw)

  def sms(raw: String): Either[String, Recipient] = parse(Channel.Sms, raw)

  def slack(raw: String): Either[String, Recipient] = parse(Channel.Slack, raw)

  def telegram(raw: String): Either[String, Recipient] = parse(Channel.Telegram, raw)

  /** The address a plugin of that channel would accept, parsed by that channel's own rule. */
  def parse(channel: Channel, raw: String): Either[String, Recipient] =
    channel.address(raw).map(Recipient(channel, _))
}
