package kots.notify

import cats.Id
import munit.FunSuite

/** A channel an adapter module defines is served without a change to the core. */
class OpenChannelSpec extends FunSuite {

  private object Pigeon extends Channel("Pigeon") {
    override def address(raw: String): Either[String, String] =
      Either.cond(raw.matches("loft-[0-9]+"), raw, s"pigeon recipient is not a loft: $raw")
  }

  private final class Loft extends NotificationPlugin[Id] {
    var sent: List[(Recipient, RenderedMessage)] = Nil
    def channel: Channel = Pigeon
    def send(recipient: Recipient, message: RenderedMessage): Id[DeliveryOutcome] = {
      sent = (recipient, message) :: sent
      DeliveryOutcome.Delivered
    }
  }

  test("a notification of a channel the core never heard of reaches its plugin through the dispatcher") {
    val loft = new Loft
    val notifier = Notifier.of[Id, String](NotificationPlugins.of(Seq(loft)), text => RenderedMessage("", text))
    val to = Recipient.parse(Pigeon, "loft-7").fold(sys.error, identity)
    assertEquals(notifier.notify(to, "coo"), Right(DeliveryOutcome.Delivered))
    assertEquals(loft.sent, List((to, RenderedMessage("", "coo"))))
  }

  test("the address of a new channel is parsed by that channel's own rule") {
    assertEquals(Recipient.parse(Pigeon, "nest"), Left("pigeon recipient is not a loft: nest"))
  }

  test("a channel is told by its name") {
    assertEquals(Pigeon, Channel.named("Pigeon").fold(sys.error, identity))
    assertEquals(Pigeon.hashCode, "Pigeon".hashCode)
    assertEquals(Pigeon.toString, "Pigeon")
    assertNotEquals[Any, Any](Pigeon, "Pigeon")
    assertNotEquals[Any, Any](Pigeon, Channel.Email)
  }

  test("a built-in channel read back by name is the built-in") {
    List(Channel.Email, Channel.Sms, Channel.Slack, Channel.Telegram).foreach(channel => assert(Channel.named(channel.name) == Right(channel)))
    assert(Channel.named("Email").exists(_.form == TemplateForm.Mail))
  }

  test("a channel read back by name that no module knows takes the default rules") {
    val other = Channel.named("Carrier").fold(sys.error, identity)
    assertEquals(other.form, TemplateForm.Short)
    assertEquals(Recipient.parse(other, "  x ").map(_.address), Right("x"))
    assertEquals(Recipient.parse(other, " "), Left("carrier recipient is empty"))
  }

  test("a blank or padded channel name is refused") {
    List("", " ", " Email", "Em\nail").foreach(raw => assert(Channel.named(raw).isLeft, raw))
  }
}
