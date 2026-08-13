package kots.notify.smtp

import cats.effect.unsafe.implicits.global
import kots.notify.{Channel, DeliveryOutcome, Recipient, RenderedMessage}
import munit.FunSuite

import java.time.Duration

/** Email over SMTP, one conversation per message, driven against a server on a kernel-allocated port. */
class SmtpEmailPluginSpec extends FunSuite {

  private val message = RenderedMessage(
    "Booking confirmed",
    "Your booking of Check-up with Dr A is confirmed for 2026-10-02T09:00Z.",
  )

  private val calendar =
    """BEGIN:VCALENDAR
      |VERSION:2.0
      |METHOD:CANCEL
      |BEGIN:VEVENT
      |UID:11111111-1111-1111-1111-111111111111
      |END:VEVENT
      |END:VCALENDAR""".stripMargin

  private def pluginFor(smtp: TestSmtp, timeout: Duration = Duration.ofSeconds(10)): SmtpEmailPlugin =
    new SmtpEmailPlugin(SmtpConfig("127.0.0.1", smtp.port, "bookings@cita.test", timeout))

  test("a delivered mail reaches the server with its recipient, sender, subject and body") {
    val smtp = new TestSmtp().start()
    try {
      val recipient = Recipient.email("ada@cita.test").toOption.get
      assertEquals(pluginFor(smtp).send(recipient, message).unsafeRunSync(), DeliveryOutcome.Delivered)
      val received = smtp.messages
      assertEquals(received.size, 1)
      assertEquals(received.head.recipients, List("ada@cita.test"))
      assertEquals(received.head.from, "bookings@cita.test")
      assertEquals(received.head.subject, "Booking confirmed")
      assert(received.head.body.contains("Check-up"), received.head.body)
      assert(received.head.body.contains("Dr A"), received.head.body)
      assert(received.head.body.contains("2026-10-02T09:00Z"), received.head.body)
    } finally smtp.stop()
  }

  test("a cancelled booking's calendar part says CANCEL, so a client removes it") {
    val smtp = new TestSmtp().start()
    try {
      val recipient = Recipient.email("ada@cita.test").toOption.get
      val cancelled = message.copy(calendar = Some(calendar))
      assertEquals(pluginFor(smtp).send(recipient, cancelled).unsafeRunSync(), DeliveryOutcome.Delivered)
      val body = smtp.messages.head.body
      assert(body.contains("method=CANCEL"), body)
      assert(body.contains("METHOD:CANCEL"), body)
    } finally smtp.stop()
  }

  test("a recipient the server refuses is a refusal, not a delivery") {
    val smtp = new TestSmtp(refuseRecipients = true).start()
    try {
      val recipient = Recipient.email("nobody@cita.test").toOption.get
      val outcome = pluginFor(smtp).send(recipient, message).unsafeRunSync()
      assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
      assertEquals(smtp.messages, Nil)
    } finally smtp.stop()
  }

  test("a server that is not listening is a refusal, not a raise") {
    val smtp = new TestSmtp().start()
    val stopped = new TestSmtp().start()
    val port = stopped.port
    stopped.stop()
    val offline = new SmtpEmailPlugin(SmtpConfig("127.0.0.1", port, "bookings@cita.test", Duration.ofMillis(500)))
    try {
      val recipient = Recipient.email("ada@cita.test").toOption.get
      val outcome = offline.send(recipient, message).unsafeRunSync()
      assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    } finally smtp.stop()
  }

  test("the plugin serves the email channel") {
    val smtp = new TestSmtp().start()
    try assertEquals(pluginFor(smtp).channel, Channel.Email)
    finally smtp.stop()
  }

  test("a subject outside ascii travels as an encoded word, so a client reads it") {
    assertEquals(SmtpSession.encoded("Booking confirmed"), "Booking confirmed")
    assertEquals(SmtpSession.encoded("Termin bestätigt"), "=?utf-8?B?VGVybWluIGJlc3TDpHRpZ3Q=?=")
  }

  test("the attached calendar declares the method it carries, and REQUEST when it declares none") {
    assertEquals(SmtpSession.method(calendar), "CANCEL")
    assertEquals(SmtpSession.method("BEGIN:VCALENDAR\nEND:VCALENDAR"), "REQUEST")
  }

  test("a line that begins with a dot is doubled, so it is not read as the end of the message") {
    assertEquals(SmtpSession.escaped(".hidden"), "..hidden")
    assertEquals(SmtpSession.escaped("plain"), "plain")
  }
}