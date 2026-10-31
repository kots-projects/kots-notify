package kots.notify.slack

import cats.effect.IO
import io.circe.Json
import kots.http.{Address, Client, Header, Method, Request, Unexpected}
import kots.http.json.JsonBody
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RefusalKind, RenderedMessage}

import java.time.Duration

/** The Slack workspace a message is posted to, and the bot that posts it. */
final case class SlackConfig(token: String, base: Address, timeout: Duration) {
  override def toString: String = s"SlackConfig(***, $base, $timeout)"
}

/** A message posted to a Slack channel by the caller's client. */
final class SlackImPlugin(config: SlackConfig, client: Client) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Slack

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    client
      .send(
        Request(
          config.base.path("api", "chat.postMessage"),
          Method.Post,
          List(Header("Accept", "application/json"), Header("Authorization", s"Bearer ${config.token}")),
          JsonBody(SlackImPlugin.payload(recipient.address, message.body)),
          config.timeout,
        ),
      )
      .flatMap(reply => IO.fromEither(reply.expect(200)))
      .attempt
      .map {
        case Right(reply)                     => SlackImPlugin.outcome(reply.body)
        case Left(Unexpected(reply))          => DeliveryOutcome.Refused(s"slack answered ${reply.status}", RefusalKind.Remote)
        case Left(error: java.io.IOException) => DeliveryOutcome.Refused(s"slack transport failed: ${error.getMessage}", RefusalKind.Unreachable)
        case Left(error)                      => DeliveryOutcome.Refused(s"slack failed: ${error.getMessage}", RefusalKind.Unreachable)
      }
}

object SlackImPlugin {

  /** The outcome of a 200 answer: Slack reports refusal in the body. */
  def outcome(body: String): DeliveryOutcome =
    io.circe.parser.parse(body).toOption.map(_.hcursor) match {
      case None => DeliveryOutcome.Refused("slack answered a body that is not json", RefusalKind.Remote)
      case Some(read) =>
        if (read.get[Boolean]("ok").contains(true)) DeliveryOutcome.Delivered
        else DeliveryOutcome.Refused(s"slack refused: ${read.get[String]("error").getOrElse("no reason given")}", RefusalKind.Remote)
    }

  /** The body chat.postMessage reads: the channel, the text, links not unfurled. */
  def payload(channel: String, text: String): Json =
    Json.obj("channel" -> Json.fromString(channel), "text" -> Json.fromString(text), "unfurl_links" -> Json.False)
}
