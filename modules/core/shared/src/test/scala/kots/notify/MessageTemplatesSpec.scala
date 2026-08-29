package kots.notify

import cats.Id
import munit.FunSuite

/** Templates rendered by key and locale from a catalogue, per the form of the channel. */
class MessageTemplatesSpec extends FunSuite {

  private val invite = TemplateKey.parse("invite").fold(sys.error, identity)

  private def call(locale: Spoken, arguments: Map[String, String] = Map("guest" -> "Ana", "date" -> "2027-03-01")) =
    TemplateCall(invite, locale, arguments)

  private def rendered(channel: Channel, locale: Spoken) =
    Spoken.templates.render(channel, call(locale)).fold(r => fail(r.reason), identity)

  test("one template renders in two languages for email, subject and body") {
    val en = rendered(Channel.Email, Spoken.En)
    val es = rendered(Channel.Email, Spoken.EsMx)
    assertEquals(en.subject, "You are invited, Ana")
    assertEquals(en.body, "Hello Ana, join us on 2027-03-01. Ana, reply soon.")
    assertEquals(es.subject, "Estas invitado, Ana")
    assertEquals(es.body, "Hola Ana, te esperamos el 2027-03-01. Ana, responde pronto.")
  }

  test("a short text channel gets one short text and no subject") {
    assertEquals(rendered(Channel.Sms, Spoken.En), RenderedMessage("", "Ana: party on 2027-03-01"))
    assertEquals(rendered(Channel.Telegram, Spoken.EsMx), RenderedMessage("", "Ana: fiesta el 2027-03-01"))
  }

  test("an approved template carries its name, language and parameters in order of first use") {
    object Approved extends Channel("Approved") { override def form: TemplateForm = TemplateForm.Approved }
    val message = rendered(Approved, Spoken.EsMx)
    assertEquals(message.template, Some(TemplateReference("invite", "es_MX", List("guest", "date").map(Map("guest" -> "Ana", "date" -> "2027-03-01")))))
    assertEquals(message.body, "Hola Ana, fiesta el 2027-03-01")
  }

  test("a locale the catalogue does not hold is a refusal, not an empty message") {
    val refusal = Spoken.templates.render(Channel.Email, call(Spoken.Fr))
    assertEquals(refusal, Left(TemplateRefusal.Absent(invite, "fr", "subject")))
    assert(refusal.left.exists(_.reason.contains("locale fr")))
  }

  test("a key the catalogue does not hold is a refusal naming the part") {
    val unknown = TemplateKey.parse("unknown").fold(sys.error, identity)
    assertEquals(Spoken.templates.render(Channel.Sms, TemplateCall(unknown, Spoken.En, Map.empty)), Left(TemplateRefusal.Absent(unknown, "en", "short")))
  }

  test("a placeholder without a value is a refusal, never sent as braces") {
    val result = Spoken.templates.render(Channel.Sms, call(Spoken.En, Map("guest" -> "Ana")))
    assertEquals(result, Left(TemplateRefusal.Unfilled(invite, "en", List("date"))))
  }

  test("values are literal: a value that looks like a placeholder or a group reference is kept") {
    val message = Spoken.templates.render(Channel.Sms, call(Spoken.En, Map("guest" -> "{date} $1 \\", "date" -> "d"))).fold(r => fail(r.reason), identity)
    assertEquals(message.body, "{date} $1 \\: party on d")
  }

  test("a template without placeholders renders without values") {
    val bare = TemplateKey.parse("bare").fold(sys.error, identity)
    assertEquals(Spoken.templates.render(Channel.Sms, TemplateCall(bare, Spoken.En, Map.empty)), Right(RenderedMessage("", "no placeholders")))
  }

  test("a check lists what stops a template for a channel in each locale") {
    val unknown = TemplateKey.parse("unknown").fold(sys.error, identity)
    assertEquals(Spoken.templates.check(Channel.Email, invite, List(Spoken.En, Spoken.EsMx)), Nil)
    assertEquals(Spoken.templates.check(Channel.Email, unknown, List(Spoken.En)).size, 2)
    assertEquals(Spoken.templates.check(Channel.Email, invite, List(Spoken.Fr)).size, 2)
  }

  test("a template key is lower case letters, digits and underscores, led by a letter") {
    assert(TemplateKey.parse("invite_2").isRight)
    List("", "Invite", "2fast", "a.b", "a b", "a-b", "x" * 65).foreach(raw => assert(TemplateKey.parse(raw).isLeft, raw))
    assertEquals(invite.toString, "invite")
  }

  test("a notifier worded from templates sends the text of the recipient's channel") {
    var sent: List[RenderedMessage] = Nil
    val plugin = new NotificationPlugin[Id] {
      def channel: Channel = Channel.Sms
      def send(recipient: Recipient, message: RenderedMessage): Id[DeliveryOutcome] = { sent = message :: sent; DeliveryOutcome.Delivered }
    }
    val notifier = Notifier.templated[Id, Spoken, Spoken](NotificationPlugins.of(Seq(plugin)), Spoken.templates)(locale => call(locale))
    val to = Recipient.sms("+34600000000").fold(sys.error, identity)
    assertEquals(notifier.notify(to, Spoken.EsMx), Right(DeliveryOutcome.Delivered))
    assertEquals(sent, List(RenderedMessage("", "Ana: fiesta el 2027-03-01")))
  }

  test("a notifier whose template is missing refuses and sends nothing") {
    var sent = 0
    val plugin = new NotificationPlugin[Id] {
      def channel: Channel = Channel.Sms
      def send(recipient: Recipient, message: RenderedMessage): Id[DeliveryOutcome] = { sent += 1; DeliveryOutcome.Delivered }
    }
    val notifier = Notifier.templated[Id, Spoken, Spoken](NotificationPlugins.of(Seq(plugin)), Spoken.templates)(locale => call(locale))
    val to = Recipient.sms("+34600000000").fold(sys.error, identity)
    assertEquals(notifier.notify(to, Spoken.Fr), Left(NotificationRefusal.Unrenderable(Channel.Sms, "no text for invite.short in locale fr")))
    assertEquals(sent, 0)
  }
}
