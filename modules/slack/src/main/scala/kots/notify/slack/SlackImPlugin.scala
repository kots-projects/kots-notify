package kots.notify.slack

import cats.effect.IO
import cats.syntax.all._
import kots.http.{Client, Header, Request}
import kots.notify.{Channel, DeliveryOutcome, Json, NotificationPlugin, Recipient, RenderedMessage}

import java.time.Duration

/** The Slack workspace a message is posted to, and the bot that posts it. */
final case class SlackConfig(token: String, baseUri: String, timeout: Duration)

/** A message posted to a Slack channel through the web API. */
final class SlackImPlugin(config: SlackConfig) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Slack

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    Client
      .send(
        Client.build(
          Request(
            uri = s"${config.baseUri}/api/chat.postMessage",
            method = "POST",
            contentType = Some("application/json"),
            headers = List(Header("Accept", "application/json"), Header("Authorization", s"Bearer ${config.token}")),
            body = SlackImPlugin.payload(recipient.address, message.body),
            timeout = config.timeout,
          ),
        ),
        config.timeout,
      )
      .attempt
      .map {
        case Right(response) if response.status == 200 => DeliveryOutcome.Delivered
        case Right(response)                          => DeliveryOutcome.Refused(s"slack answered ${response.status}")
        case Left(error: java.io.IOException)         => DeliveryOutcome.Refused(s"slack transport failed: ${error.getMessage}")
        case Left(error)                              => DeliveryOutcome.Refused(s"slack failed: ${error.getMessage}")
      }
}

object SlackImPlugin {

  def payload(channel: String, text: String): String =
    s"""{"channel":"${Json.identifier(channel)}","text":"${Json.text(text)}","unfurl_links":false}"""
}