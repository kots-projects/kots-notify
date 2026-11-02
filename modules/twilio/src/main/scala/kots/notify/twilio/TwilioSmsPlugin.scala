package kots.notify.twilio

import cats.effect.IO
import io.circe.parser
import kots.http.{Address, Body, Client, Header, Method, Request, Unexpected}
import kots.notify.{Channel, DeliveryOutcome, ProviderMessageId, Recipient, RefusalKind, RenderedMessage, Submission, TrackedPlugin}

import java.nio.charset.StandardCharsets
import java.time.Duration
import java.util.Base64

/** The Twilio account a message is sent from, and where its API is reached. */
final case class TwilioConfig(accountSid: String, authToken: String, fromNumber: String, base: Address, timeout: Duration) {
  override def toString: String = s"TwilioConfig($accountSid, ***, $fromNumber, $base, $timeout)"
}

/** SMS over the Twilio messages API, by the caller's client; the message sid names it for callbacks. */
final class TwilioSmsPlugin private (config: TwilioConfig, client: Client, callback: Option[CallbackAddress]) extends TrackedPlugin[IO] {

  def this(config: TwilioConfig, client: Client) = this(config, client, None)

  /** This plugin, asking for the states of each message at `address`. */
  def reporting(address: CallbackAddress): TwilioSmsPlugin = new TwilioSmsPlugin(config, client, Some(address))

  def channel: Channel = Channel.Sms

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    submit(recipient, message).map(Submission.outcome)

  def submit(recipient: Recipient, message: RenderedMessage): IO[Submission] =
    client
      .send(request(recipient, message))
      .flatMap(reply => IO.fromEither(reply.expect(201)))
      .attempt
      .map {
        case Right(reply)                     => Submission.Accepted(TwilioSmsPlugin.sid(reply.body))
        case Left(Unexpected(reply))          => Submission.Rejected(s"twilio answered ${reply.status}", RefusalKind.Remote)
        case Left(error: java.io.IOException) => Submission.Rejected(s"twilio transport failed: ${error.getMessage}", RefusalKind.Unreachable)
        case Left(error)                      => Submission.Rejected(s"twilio failed: ${error.getMessage}", RefusalKind.Unreachable)
      }

  private def request(recipient: Recipient, message: RenderedMessage): Request =
    Request(
      config.base.path("2010-04-01", "Accounts", config.accountSid, "Messages.json"),
      Method.Post,
      List(Header("Accept", "application/json"), Header("Authorization", authorization)),
      Body.Form(List("Body" -> message.body, "From" -> config.fromNumber, "To" -> recipient.address) ++ callback.map("StatusCallback" -> _.value)),
      config.timeout,
    )

  private def authorization: String = {
    val raw = s"${config.accountSid}:${config.authToken}"
    s"Basic ${Base64.getEncoder.encodeToString(raw.getBytes(StandardCharsets.UTF_8))}"
  }
}

object TwilioSmsPlugin {

  private def sid(body: String): Option[ProviderMessageId] =
    parser.parse(body).toOption.flatMap(_.hcursor.get[String]("sid").toOption).flatMap(ProviderMessageId.parse(_).toOption)
}
