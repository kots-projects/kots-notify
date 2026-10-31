package kots.notify

import cats.Id
import munit.FunSuite

/** The dispatcher: the plugin of the recipient's channel, handed the message already translated. */
class NotifierSpec extends FunSuite {

  import NotifierSpec.Said

  private final class RecordingPlugin(val channel: Channel, outcome: DeliveryOutcome) extends NotificationPlugin[Id] {
    var sent: List[(Recipient, RenderedMessage)] = Nil
    def send(recipient: Recipient, message: RenderedMessage): Id[DeliveryOutcome] = {
      sent = (recipient, message) :: sent
      outcome
    }
  }

  private val notification = Said("Booking confirmed", "Your booking of S with P is confirmed.")
  private val rendered: Said => RenderedMessage = said => RenderedMessage(said.subject, said.body)

  test("a notification goes to the plugin of the recipient's channel, already translated") {
    val email = new RecordingPlugin(Channel.Email, DeliveryOutcome.Delivered)
    val sms = new RecordingPlugin(Channel.Sms, DeliveryOutcome.Delivered)
    val notifier = Notifier.of[Id, Said](NotificationPlugins.of(Seq(email, sms)), rendered)
    val recipient = Recipient.email("ada@example.test").toOption.get
    assertEquals(notifier.notify(recipient, notification), Right(DeliveryOutcome.Delivered))
    assertEquals(email.sent.size, 1)
    assertEquals(sms.sent, Nil)
    assertEquals(email.sent.head._1, recipient)
    assertEquals(email.sent.head._2.subject, "Booking confirmed")
  }

  test("a channel with no registered plugin is refused by name") {
    val notifier = Notifier.of[Id, Said](NotificationPlugins.of(Seq(new RecordingPlugin(Channel.Email, DeliveryOutcome.Delivered))), rendered)
    val recipient = Recipient.telegram("123").toOption.get
    assertEquals(notifier.notify(recipient, notification), Left(NotificationRefusal.NoPluginFor(Channel.Telegram)))
  }

  test("a plugin that refuses becomes a refusal naming the channel, the reason and its kind") {
    val plugin = new RecordingPlugin(Channel.Slack, DeliveryOutcome.Refused("channel archived", RefusalKind.Recipient))
    val notifier = Notifier.of[Id, Said](NotificationPlugins.of(Seq(plugin)), rendered)
    val recipient = Recipient.slack("#bookings").toOption.get
    assertEquals(notifier.notify(recipient, notification), Left(NotificationRefusal.Undelivered(Channel.Slack, "channel archived", RefusalKind.Recipient)))
  }

  test("the last plugin registered for a channel wins") {
    val first = new RecordingPlugin(Channel.Email, DeliveryOutcome.Refused("stale", RefusalKind.Remote))
    val second = new RecordingPlugin(Channel.Email, DeliveryOutcome.Delivered)
    val notifier = Notifier.of[Id, Said](NotificationPlugins.of(Seq(first, second)), rendered)
    val recipient = Recipient.email("ada@example.test").toOption.get
    assertEquals(notifier.notify(recipient, notification), Right(DeliveryOutcome.Delivered))
    assertEquals(first.sent, Nil)
    assertEquals(second.sent.size, 1)
  }
}
private object NotifierSpec {

  final case class Said(subject: String, body: String)
}
