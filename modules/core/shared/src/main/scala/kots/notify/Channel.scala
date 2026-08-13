package kots.notify

/** A channel one notification can travel over, each with its own plugin. */
sealed abstract class Channel(val name: String) extends Product with Serializable

object Channel {

  case object Email extends Channel("Email")

  case object Sms extends Channel("Sms")

  case object Slack extends Channel("Slack")

  case object Telegram extends Channel("Telegram")
}