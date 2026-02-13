package kots.notify.telegram

import cats.effect.IO
import cats.syntax.all._
import kots.http.{Client, Header, Request}
import kots.notify.{Channel, DeliveryOutcome, Json, NotificationPlugin, Recipient, RenderedMessage}

import java.time.Duration

/** The Telegram bot that sends a message, and where its api is reached. */
final case class TelegramConfig(botToken: String, baseUri: String, timeout: Duration)

/** A message sent to a Telegram chat by a bot. */
final class TelegramImPlugin(config: TelegramConfig) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Telegram

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    Client
      .send(
        Client.build(
          Request(
            uri = s"${config.baseUri}/bot${config.botToken}/sendMessage",
            method = "POST",
            contentType = Some("application/json"),
            headers = List(Header("Accept", "application/json")),
            body = TelegramImPlugin.payload(recipient.address, message.body),
            timeout = config.timeout,
          ),
        ),
        config.timeout,
      )
      .attempt
      .map {
        case Right(response) if response.status == 200 => DeliveryOutcome.Delivered
        case Right(response)                          => DeliveryOutcome.Refused(s"telegram answered ${response.status}")
        case Left(error: java.io.IOException)         => DeliveryOutcome.Refused(s"telegram transport failed: ${error.getMessage}")
        case Left(error)                              => DeliveryOutcome.Refused(s"telegram failed: ${error.getMessage}")
      }
}

object TelegramImPlugin {

  def payload(chatId: String, text: String): String =
    s"""{"chat_id":"${Json.identifier(chatId)}","text":"${Json.text(text)}"}"""
}