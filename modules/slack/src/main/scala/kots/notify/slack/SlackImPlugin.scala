package kots.notify.slack

import cats.effect.IO
import kots.http.{Address, Body, Client, Header, Method, Request, Unexpected}
import kots.notify.{Channel, DeliveryOutcome, Json, NotificationPlugin, Recipient, RenderedMessage}

import java.time.Duration

/** The Slack workspace a message is posted to, and the bot that posts it. */
final case class SlackConfig(token: String, base: Address, timeout: Duration)

/** A message posted to a Slack channel through the web API. */
final class SlackImPlugin(config: SlackConfig) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Slack

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    Client
      .send(
        Request(
          config.base.path("api", "chat.postMessage"),
          Method.Post,
          List(Header("Accept", "application/json"), Header("Authorization", s"Bearer ${config.token}")),
          Body.Text("application/json", SlackImPlugin.payload(recipient.address, message.body)),
          config.timeout,
        ),
        config.timeout,
      )
      .flatMap(reply => IO.fromEither(reply.expect(200)))
      .attempt
      .map {
        case Right(_)                         => DeliveryOutcome.Delivered
        case Left(Unexpected(reply))          => DeliveryOutcome.Refused(s"slack answered ${reply.status}")
        case Left(error: java.io.IOException) => DeliveryOutcome.Refused(s"slack transport failed: ${error.getMessage}")
        case Left(error)                      => DeliveryOutcome.Refused(s"slack failed: ${error.getMessage}")
      }
}

object SlackImPlugin {

  def payload(channel: String, text: String): String =
    s"""{"channel":"${Json.identifier(channel)}","text":"${Json.text(text)}","unfurl_links":false}"""
}
