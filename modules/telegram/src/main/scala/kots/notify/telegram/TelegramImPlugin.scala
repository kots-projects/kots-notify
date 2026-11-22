package kots.notify.telegram

import cats.effect.IO
import kots.http.{Address, Body, Client, Header, Method, Request, Unexpected}
import kots.notify.{Channel, DeliveryOutcome, Json, NotificationPlugin, Recipient, RenderedMessage}

import java.time.Duration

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
          Body.Text("application/json", TelegramImPlugin.payload(recipient.address, message.body)),
          config.timeout,
        ),
      )
      .flatMap(reply => IO.fromEither(reply.expect(200)))
      .attempt
      .map {
        case Right(_)                         => DeliveryOutcome.Delivered
        case Left(Unexpected(reply))          => DeliveryOutcome.Refused(s"telegram answered ${reply.status}")
        case Left(error: java.io.IOException) => DeliveryOutcome.Refused(s"telegram transport failed: ${error.getMessage}")
        case Left(error)                      => DeliveryOutcome.Refused(s"telegram failed: ${error.getMessage}")
      }
}

object TelegramImPlugin {

  def payload(chatId: String, text: String): String =
    s"""{"chat_id":"${Json.identifier(chatId)}","text":"${Json.text(text)}"}"""
}
