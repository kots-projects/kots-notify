package kots.notify.slack

import cats.effect.IO
import io.circe.{Json, parser}
import kots.http.{Address, Client, Header, Method, Reply, Request, Unexpected}
import kots.http.json.JsonBody
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RenderedMessage}

import java.time.Duration
import scala.util.control.NoStackTrace

/** The Slack workspace a message is posted to, and the bot that posts it. */
final case class SlackConfig(token: String, base: Address, timeout: Duration)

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
      .flatMap(reply => IO.fromEither(SlackImPlugin.accepted(reply)))
      .attempt
      .map {
        case Right(_)                                => DeliveryOutcome.Delivered
        case Left(Unexpected(reply))                 => DeliveryOutcome.Refused(s"slack answered ${reply.status}")
        case Left(SlackImPlugin.ApiRefusal(reason))  => DeliveryOutcome.Refused(s"slack refused: $reason")
        case Left(error: java.io.IOException)        => DeliveryOutcome.Refused(s"slack transport failed: ${error.getMessage}")
        case Left(error)                             => DeliveryOutcome.Refused(s"slack failed: ${error.getMessage}")
      }
}

object SlackImPlugin {

  /** The api answered 200 but refused the message. */
  private[slack] final case class ApiRefusal(reason: String) extends Exception(reason) with NoStackTrace

  /** The reply counts as a delivery only when the api says so. */
  private[slack] def accepted(reply: Reply): Either[ApiRefusal, Unit] =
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
            case false => Left(ApiRefusal(json.hcursor.get[String]("error").getOrElse("ok was false")))
          }
      }

  /** The body chat.postMessage reads: the channel, the text, links not unfurled. */
  def payload(channel: String, text: String): Json =
    Json.obj("channel" -> Json.fromString(channel), "text" -> Json.fromString(text), "unfurl_links" -> Json.False)
}
