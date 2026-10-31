package kots.notify.telegram

import cats.effect.IO
import io.circe.Json
import kots.http.{Address, Client, Header, Method, Request, Unexpected}
import kots.http.json.JsonBody
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RefusalKind, RenderedMessage}

import java.time.Duration

/** The Telegram bot that sends a message, and where its api is reached. */
final case class TelegramConfig(botToken: String, base: Address, timeout: Duration) {
  override def toString: String = s"TelegramConfig(***, $base, $timeout)"
}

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
      .attempt
      .map {
        case Right(_)                         => DeliveryOutcome.Delivered
        case Left(Unexpected(reply))          => DeliveryOutcome.Refused(s"telegram answered ${reply.status}", RefusalKind.Remote)
        case Left(error: java.io.IOException) => DeliveryOutcome.Refused(s"telegram transport failed: ${error.getMessage}", RefusalKind.Unreachable)
        case Left(error)                      => DeliveryOutcome.Refused(s"telegram failed: ${error.getMessage}", RefusalKind.Unreachable)
      }
}

object TelegramImPlugin {

  /** The body sendMessage reads: the chat and the text. */
  def payload(chatId: String, text: String): Json =
    Json.obj("chat_id" -> Json.fromString(chatId), "text" -> Json.fromString(text))
}
