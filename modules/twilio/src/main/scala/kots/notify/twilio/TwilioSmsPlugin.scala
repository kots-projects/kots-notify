package kots.notify.twilio

import cats.effect.IO
import kots.http.{Address, Body, Client, Header, Method, Request, Unexpected}
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RenderedMessage}

import java.nio.charset.StandardCharsets
import java.time.Duration
import java.util.Base64

/** The Twilio account a message is sent from, and where its API is reached. */
final case class TwilioConfig(accountSid: String, authToken: String, fromNumber: String, base: Address, timeout: Duration)

/** SMS over the Twilio messages API, by the caller's client. */
final class TwilioSmsPlugin(config: TwilioConfig, client: Client) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Sms

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    client
      .send(request(recipient, message))
      .flatMap(reply => IO.fromEither(reply.expect(201)))
      .attempt
      .map {
        case Right(_)                         => DeliveryOutcome.Delivered
        case Left(Unexpected(reply))          => DeliveryOutcome.Refused(s"twilio answered ${reply.status}")
        case Left(error: java.io.IOException) => DeliveryOutcome.Refused(s"twilio transport failed: ${error.getMessage}")
        case Left(error)                      => DeliveryOutcome.Refused(s"twilio failed: ${error.getMessage}")
      }

  private def request(recipient: Recipient, message: RenderedMessage): Request =
    Request(
      config.base.path("2010-04-01", "Accounts", config.accountSid, "Messages.json"),
      Method.Post,
      List(Header("Accept", "application/json"), Header("Authorization", authorization)),
      Body.Form(List("Body" -> message.body, "From" -> config.fromNumber, "To" -> recipient.address)),
      config.timeout,
    )

  private def authorization: String = {
    val raw = s"${config.accountSid}:${config.authToken}"
    s"Basic ${Base64.getEncoder.encodeToString(raw.getBytes(StandardCharsets.UTF_8))}"
  }
}
