package kots.notify.whatsapp

import cats.effect.IO
import io.circe.{Json, parser}
import kots.http.json.JsonBody
import kots.http.{Address, Client, Header, Method, Request, Unexpected}
import kots.notify._

import java.time.Duration

/** The WhatsApp channel: an approved template sent to a number in E.164 form. */
object WhatsAppChannel extends Channel("WhatsApp") {

  override def form: TemplateForm = TemplateForm.Approved

  override def address(raw: String): Either[String, String] = {
    val number = raw.filterNot(c => c == ' ' || c == '-' || c == '(' || c == ')' || c == '.')
    Either.cond(number.matches("\\+[1-9][0-9]{6,14}"), number, s"whatsapp recipient is not an E.164 number: $raw")
  }
}

/** The business phone number a template is sent from, its token, and where the Cloud API is reached. */
final case class WhatsAppConfig(accessToken: String, phoneNumberId: String, apiVersion: String, base: Address, timeout: Duration) {
  override def toString: String = s"WhatsAppConfig(***, $phoneNumberId, $apiVersion, $base, $timeout)"
}

object WhatsAppConfig {

  /** The host of the public Cloud API. */
  val Graph: String = "https://graph.facebook.com"
}

/** Template messages over the WhatsApp Cloud API messages endpoint. */
final class WhatsAppPlugin(config: WhatsAppConfig, client: Client) extends TrackedPlugin[IO] {

  def channel: Channel = WhatsAppChannel

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    submit(recipient, message).map(Submission.outcome)

  def submit(recipient: Recipient, message: RenderedMessage): IO[Submission] =
    message.template match {
      case None => IO.pure(Submission.Rejected("whatsapp sends approved template messages only", RefusalKind.Local))
      case Some(template) =>
        client
          .send(
            Request(
              config.base.path(config.apiVersion, config.phoneNumberId, "messages"),
              Method.Post,
              List(Header("Accept", "application/json"), Header("Authorization", s"Bearer ${config.accessToken}")),
              JsonBody(WhatsAppPlugin.payload(recipient.address, template)),
              config.timeout,
            ),
          )
          .flatMap(reply => IO.fromEither(reply.expect(200)))
          .attempt
          .map {
            case Right(reply)                     => Submission.Accepted(WhatsAppPlugin.messageId(reply.body))
            case Left(Unexpected(reply))          => Submission.Rejected(WhatsAppPlugin.refusal(reply.status, reply.body), RefusalKind.Remote)
            case Left(error: java.io.IOException) => Submission.Rejected(s"whatsapp transport failed: ${error.getMessage}", RefusalKind.Unreachable)
            case Left(error)                      => Submission.Rejected(s"whatsapp failed: ${error.getMessage}", RefusalKind.Unreachable)
          }
    }
}

object WhatsAppPlugin {

  /** The body of a template message of the Cloud API. */
  def payload(to: String, template: TemplateReference): Json = {
    val components =
      if (template.parameters.isEmpty) Nil
      else
        List(
          Json.obj(
            "type" -> Json.fromString("body"),
            "parameters" -> Json.arr(template.parameters.map(text => Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString(text))): _*),
          ),
        )
    Json.obj(
      "messaging_product" -> Json.fromString("whatsapp"),
      "recipient_type" -> Json.fromString("individual"),
      "to" -> Json.fromString(to),
      "type" -> Json.fromString("template"),
      "template" -> Json.obj(
        List("name" -> Json.fromString(template.name), "language" -> Json.obj("code" -> Json.fromString(template.language))) ++
          (if (components.isEmpty) Nil else List("components" -> Json.arr(components: _*))): _*,
      ),
    )
  }

  private def messageId(body: String): Option[ProviderMessageId] =
    parser
      .parse(body)
      .toOption
      .flatMap(_.hcursor.downField("messages").downArray.get[String]("id").toOption)
      .flatMap(ProviderMessageId.parse(_).toOption)

  private def refusal(status: Int, body: String): String = {
    val code = parser.parse(body).toOption.flatMap(_.hcursor.downField("error").get[Int]("code").toOption)
    code.fold(s"whatsapp answered $status")(c => s"whatsapp answered $status (error $c)")
  }
}
