package kots.notify

/** A channel one notification can travel over; an adapter module may define its own. */
abstract class Channel(val name: String) {

  /** How a message for this channel is worded from a catalogue. */
  def form: TemplateForm = TemplateForm.Short

  /** The address of a recipient on this channel, parsed by the channel's own rule. */
  def address(raw: String): Either[String, String] = {
    val trimmed = raw.trim
    if (trimmed.isEmpty) Left(s"${name.toLowerCase} recipient is empty") else Right(trimmed)
  }

  final override def equals(other: Any): Boolean =
    other match {
      case that: Channel => that.name == name
      case _             => false
    }

  final override def hashCode: Int = name.hashCode

  final override def toString: String = name
}

object Channel {

  object Email extends Channel("Email") {
    override def form: TemplateForm = TemplateForm.Mail

    override def address(raw: String): Either[String, String] = {
      val address = raw.trim
      if (address.isEmpty) Left("email recipient is empty")
      else if (!address.contains("@")) Left(s"email recipient has no @: $raw")
      else if (address.startsWith("@") || address.endsWith("@")) Left(s"email recipient has an empty local part or domain: $raw")
      else if (address.exists(c => c.isWhitespace || c.isControl || c == '<' || c == '>')) Left(s"email recipient carries a space, control or bracket: $raw")
      else Right(address)
    }
  }

  object Sms extends Channel("Sms") {
    override def address(raw: String): Either[String, String] = {
      val trimmed = raw.trim
      if (!trimmed.startsWith("+")) Left(s"sms recipient has no country code: $raw")
      else {
        val address = trimmed.filter(c => c == '+' || c.isDigit)
        if (address.length <= 1) Left(s"sms recipient carries no digits: $raw") else Right(address)
      }
    }
  }

  object Slack extends Channel("Slack")

  object Telegram extends Channel("Telegram") {
    override def address(raw: String): Either[String, String] = {
      val address = raw.trim
      if (address.isEmpty) Left("telegram recipient is empty")
      else if (!address.matches("[0-9]+")) Left(s"telegram recipient is not a chat id: $raw")
      else Right(address)
    }
  }

  /** The built-in channel of that name, else a plain channel of it; a blank name is refused. */
  def named(name: String): Either[String, Channel] =
    List(Email, Sms, Slack, Telegram).find(_.name == name) match {
      case Some(known)                     => Right(known)
      case None if name.trim.isEmpty || name != name.trim || name.exists(_.isControl) => Left(s"not a channel name: $name")
      case None                            => Right(new Channel(name) {})
    }
}
