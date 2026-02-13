package kots.notify.twilio

import cats.effect.IO
import cats.syntax.all._
import kots.http.{Client, Header, Request}
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RenderedMessage}

import java.nio.charset.StandardCharsets
import java.time.Duration
import java.util.Base64

/** The Twilio account a message is sent from, and where its API is reached. */
final case class TwilioConfig(accountSid: String, authToken: String, fromNumber: String, baseUri: String, timeout: Duration)

/** SMS over the Twilio messages API. */
final class TwilioSmsPlugin(config: TwilioConfig) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Sms

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    request(recipient, message).attempt.map {
      case Right(response) if response.status == 201 => DeliveryOutcome.Delivered
      case Right(response)                         => DeliveryOutcome.Refused(s"twilio answered ${response.status}")
      case Left(error: java.io.IOException)        => DeliveryOutcome.Refused(s"twilio transport failed: ${error.getMessage}")
      case Left(error)                             => DeliveryOutcome.Refused(s"twilio failed: ${error.getMessage}")
    }

  private def request(recipient: Recipient, message: RenderedMessage): IO[kots.http.Reply] = {
    val body = TwilioSmsPlugin.form(
      Map(
        "To" -> recipient.address,
        "From" -> config.fromNumber,
        "Body" -> message.body,
      ),
    )
    Client.send(
      Client.build(
        Request(
          uri = s"${config.baseUri}/2010-04-01/Accounts/${config.accountSid}/Messages.json",
          method = "POST",
          contentType = Some("application/x-www-form-urlencoded"),
          headers = List(Header("Accept", "application/json"), Header("Authorization", authorization)),
          body = body,
          timeout = config.timeout,
        ),
      ),
      config.timeout,
    )
  }

  private def authorization: String = {
    val raw = s"${config.accountSid}:${config.authToken}"
    s"Basic ${Base64.getEncoder.encodeToString(raw.getBytes(StandardCharsets.UTF_8))}"
  }
}

object TwilioSmsPlugin {

  private def form(fields: Map[String, String]): String =
    fields
      .toList
      .sortBy(_._1)
      .map { case (key, value) => s"${urlEncode(key)}=${urlEncode(value)}" }
      .mkString("&")

  private def urlEncode(raw: String): String =
    java.net.URLEncoder.encode(raw, StandardCharsets.UTF_8)
}