package kots.notify.telegram

/** The chat of one person with the bot: a positive id under 2^52. */
final class PrivateChat private (val id: Long) extends AnyVal {

  /** The address a message to this chat is sent to. */
  def address: String = id.toString

  override def toString: String = id.toString
}

object PrivateChat {

  private val Limit: Long = 1L << 52

  def of(id: Long): Option[PrivateChat] =
    if (id > 0L && id < Limit) Some(new PrivateChat(id)) else None
}
