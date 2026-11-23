package kots.notify.telegram

import cats.effect.IO
import io.circe.{Json, parser}
import kots.http.{Address, Client, Header, Method, Reply, Request, Unexpected}
import kots.http.json.JsonBody
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RenderedMessage}

import java.time.Duration
import scala.util.control.NoStackTrace

/** The Telegram bot that sends a message, and where its api is reached. */
final case class TelegramConfig(botToken: String, base: Address, timeout: Duration)

/** A message a bot sends to a Telegram chat by the caller's client. */
final class TelegramImPlugin(config: TelegramConfig, client: Client) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Telegram

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    client
      .send(
        Request(
          config.base.path(s"bot${config.botToken}", "sendMessage"),
          Method.Post,
          List(Header("Accept", "application/json")),
          JsonBody(TelegramImPlugin.payload(recipient.address, message.body)),
          config.timeout,
        ),
      )
      .flatMap(reply => IO.fromEither(reply.expect(200)))
      .flatMap(reply => IO.fromEither(TelegramImPlugin.accepted(reply)))
      .attempt
      .map {
        case Right(_)                                   => DeliveryOutcome.Delivered
        case Left(Unexpected(reply))                    => DeliveryOutcome.Refused(s"telegram answered ${reply.status}")
        case Left(TelegramImPlugin.ApiRefusal(reason))  => DeliveryOutcome.Refused(s"telegram refused: $reason")
        case Left(error: java.io.IOException)           => DeliveryOutcome.Refused(s"telegram transport failed: ${error.getMessage}")
        case Left(error)                                => DeliveryOutcome.Refused(s"telegram failed: ${error.getMessage}")
      }
}

object TelegramImPlugin {

  /** The api answered 200 but refused the message. */
  private[telegram] final case class ApiRefusal(reason: String) extends Exception(reason) with NoStackTrace

  /** The reply counts as a delivery only when the api says so. */
  private[telegram] def accepted(reply: Reply): Either[ApiRefusal, Unit] =
    parser
      .parse(reply.body)
      .left
      .map(_ => ApiRefusal("unparsable reply"))
      .flatMap { json =>
        json.hcursor
          .get[Boolean]("ok")
          .left
          .map(_ => ApiRefusal("missing ok flag"))
          .flatMap {
            case true  => Right(())
            case false => Left(ApiRefusal(json.hcursor.get[String]("description").getOrElse("ok was false")))
          }
      }

  /** The body sendMessage reads: the chat and the text. */
  def payload(chatId: String, text: String): Json =
    Json.obj("chat_id" -> Json.fromString(chatId), "text" -> Json.fromString(text))
}
