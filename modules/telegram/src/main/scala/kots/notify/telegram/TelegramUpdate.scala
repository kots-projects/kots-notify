package kots.notify.telegram

import cats.syntax.all._
import io.circe.{ACursor, parser}

/** What one update of the bot webhook is: a start, or which other thing. */
sealed abstract class TelegramUpdate extends Product with Serializable

object TelegramUpdate {

  /** A private chat sent the start command with a parameter. */
  final case class Start(chat: PrivateChat, parameter: StartParameter) extends TelegramUpdate

  case object EditedMessage extends TelegramUpdate

  case object ChannelPost extends TelegramUpdate

  case object CallbackQuery extends TelegramUpdate

  /** An update of a kind that carries no message. */
  case object OtherKind extends TelegramUpdate

  case object GroupChat extends TelegramUpdate

  case object ChannelChat extends TelegramUpdate

  /** A message whose chat has no known type or no id of a private chat. */
  case object UnknownChat extends TelegramUpdate

  /** A private message that is no command: plain text, or no text. */
  case object NotCommand extends TelegramUpdate

  case object OtherCommand extends TelegramUpdate

  /** The start command with no parameter. */
  case object BareStart extends TelegramUpdate

  /** The start command with a parameter outside the grammar. */
  final case class RefusedStart(refusal: StartParameter.Refusal) extends TelegramUpdate

  /** Why a body is no update. */
  sealed abstract class Refusal extends Product with Serializable

  object Refusal {
    case object TooLong extends Refusal
    case object NotJson extends Refusal
    case object NotUpdate extends Refusal
  }

  val MaxLength: Int = 65536

  /** The update a webhook body carries; the length is bound before a scan. */
  def read(body: String): Either[Refusal, TelegramUpdate] =
    if (body.length > MaxLength) Left(Refusal.TooLong)
    else
      parser.parse(body).leftMap[Refusal](_ => Refusal.NotJson).flatMap { json =>
        val update = json.hcursor
        whole(update, "update_id").toRight[Refusal](Refusal.NotUpdate).map(_ => kind(update))
      }

  private def whole(cursor: ACursor, field: String): Option[Long] =
    cursor.downField(field).focus.flatMap(_.asNumber).flatMap(_.toString.toLongOption)

  private def kind(update: ACursor): TelegramUpdate = {
    def has(field: String): Boolean = update.downField(field).succeeded
    if (has("message")) said(update.downField("message"))
    else if (has("edited_message")) EditedMessage
    else if (has("channel_post") || has("edited_channel_post")) ChannelPost
    else if (has("callback_query")) CallbackQuery
    else OtherKind
  }

  private def said(message: ACursor): TelegramUpdate = {
    val chat = message.downField("chat")
    chat.get[String]("type") match {
      case Right("private") =>
        whole(chat, "id").flatMap(PrivateChat.of) match {
          case Some(known) => message.get[String]("text").fold(_ => NotCommand, command(known, _))
          case None        => UnknownChat
        }
      case Right("group") | Right("supergroup") => GroupChat
      case Right("channel")                     => ChannelChat
      case _                                    => UnknownChat
    }
  }

  private def command(chat: PrivateChat, text: String): TelegramUpdate =
    if (!text.startsWith("/")) NotCommand
    else {
      val gap = text.indexWhere(blank)
      val name = if (gap < 0) text else text.substring(0, gap)
      if (!start(name)) OtherCommand
      else {
        val parameter = if (gap < 0) "" else strip(text.substring(gap))
        if (parameter.isEmpty) BareStart
        else StartParameter.parse(parameter).fold[TelegramUpdate](RefusedStart(_), Start(chat, _))
      }
    }

  private def blank(c: Char): Boolean = c == ' ' || c == '\t'

  private def strip(text: String): String = {
    val from = text.indexWhere(c => !blank(c))
    if (from < 0) "" else text.substring(from, text.lastIndexWhere(c => !blank(c)) + 1)
  }

  private def start(name: String): Boolean =
    name == "/start" || (name.startsWith("/start@") && mention(name.substring(7)))

  private def mention(bot: String): Boolean =
    bot.length >= 5 && bot.length <= 32 && bot.forall(Grammar.word)
}
