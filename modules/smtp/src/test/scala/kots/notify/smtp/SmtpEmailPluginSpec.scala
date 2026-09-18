package kots.notify.smtp

import cats.effect.unsafe.implicits.global
import kots.notify.{Channel, DeliveryOutcome, Recipient, RenderedMessage}
import munit.FunSuite

import java.net.ServerSocket
import java.time.Duration

/** Email over SMTP, one conversation per message, driven against a mail server in a container. */
class SmtpEmailPluginSpec extends FunSuite {

  private var smtp: MailServer = _

  override def beforeAll(): Unit = smtp = MailServer.start(List("--smtp-allowed-recipients", "^ada@"))

  override def afterAll(): Unit = smtp.stop()

  override def beforeEach(context: BeforeEach): Unit = smtp.clear()

  private val message = RenderedMessage(
    "Appointment confirmed",
    "Your appointment of Check-up with Dr A is confirmed for 2026-10-02T09:00Z.",
  )

  private val calendar =
    """BEGIN:VCALENDAR
      |VERSION:2.0
      |METHOD:CANCEL
      |BEGIN:VEVENT
      |UID:11111111-1111-1111-1111-111111111111
      |END:VEVENT
      |END:VCALENDAR""".stripMargin

  private def plugin(timeout: Duration = Duration.ofSeconds(10)): SmtpEmailPlugin =
    new SmtpEmailPlugin(SmtpConfig(smtp.host, smtp.port, "desk@example.test", timeout, "client.example.test", "appointment.ics", None, SmtpSecurity.Plain))

  private val ada = Recipient.email("ada@example.test").toOption.get

  test("a delivered mail reaches the server with its recipient, sender, subject and body") {
    assertEquals(plugin().send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered)
    val received = smtp.messages
    assertEquals(received.size, 1)
    assertEquals(received.head.header("to"), Some("<ada@example.test>"))
    assertEquals(received.head.header("from"), Some("<desk@example.test>"))
    assertEquals(received.head.header("subject"), Some("Appointment confirmed"))
    assert(received.head.body.contains("Check-up with Dr A"), received.head.body)
    assert(received.head.body.contains("2026-10-02T09:00Z"), received.head.body)
  }

  test("a cancelled appointment's calendar part says CANCEL, so a client removes it") {
    val cancelled = message.copy(calendar = Some(calendar))
    assertEquals(plugin().send(ada, cancelled).unsafeRunSync(), DeliveryOutcome.Delivered)
    val body = smtp.messages.head.body
    assert(body.contains("method=CANCEL"), body)
    assert(body.contains("METHOD:CANCEL"), body)
  }

  test("a mail is stamped with the moment it was sent and an id under the client's name") {
    val before = java.time.Instant.now.minusSeconds(1).truncatedTo(java.time.temporal.ChronoUnit.SECONDS)
    assertEquals(plugin().send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered)
    val mail = smtp.messages.head
    val date = mail.header("date").map(java.time.format.DateTimeFormatter.RFC_1123_DATE_TIME.parse(_)).map(java.time.Instant.from)
    assert(date.exists(at => !at.isBefore(before) && !at.isAfter(java.time.Instant.now)), mail.headers.toString)
    assert(mail.header("message-id").exists(_.matches("<[0-9a-f-]{36}@client\\.example\\.test>")), mail.headers.toString)
  }

  test("a body outside ascii, with a line longer than a server allows, arrives as it was written") {
    val long = "Grüße aus Zürich. " * 120
    assertEquals(plugin().send(ada, message.copy(body = s"Hallo Ada,\n$long\n.")).unsafeRunSync(), DeliveryOutcome.Delivered)
    val mail = smtp.messages.head
    assertEquals(mail.header("content-transfer-encoding"), Some("quoted-printable"))
    assert(mail.body.split("\r\n").forall(_.length <= 76), mail.body)
    assert(smtp.decoded.head.contains(long.trim), smtp.decoded.head.take(400))
  }

  test("a line is quoted where it must be, and broken softly before it grows too long") {
    assertEquals(SmtpSession.quoted("plain text"), List("plain text"))
    assertEquals(SmtpSession.quoted("Grüße = 1 "), List("Gr=C3=BC=C3=9Fe =3D 1=20"))
    val broken = SmtpSession.quoted("x" * 200)
    assert(broken.forall(_.length <= 76), broken.toString)
    assertEquals(broken.map(_.stripSuffix("=")).mkString, "x" * 200)
  }

  test("the client greets the server with the name it is configured with") {
    assertEquals(plugin().send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered)
    val received = smtp.messages.head.header("received")
    assert(received.exists(_.contains("client.example.test")), received.toString)
  }

  test("the calendar travels under the configured file name, and the boundary names no product") {
    assertEquals(plugin().send(ada, message.copy(calendar = Some(calendar))).unsafeRunSync(), DeliveryOutcome.Delivered)
    val mail = smtp.messages.head
    assert(mail.body.contains("filename=\"appointment.ics\""), mail.body)
    assert(mail.header("content-type").exists(_.contains("boundary=\"=_")), mail.headers.toString)
  }

  test("a line that begins with a dot arrives whole, not as the end of the message") {
    val dotted = message.copy(body = "first\n.second\n.")
    assertEquals(plugin().send(ada, dotted).unsafeRunSync(), DeliveryOutcome.Delivered)
    assert(smtp.messages.head.body.contains("first\r\n.second\r\n."), smtp.messages.head.body)
  }

  test("a recipient the server refuses is a refusal, not a delivery") {
    val nobody = Recipient.email("nobody@example.test").toOption.get
    val outcome = plugin().send(nobody, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    assertEquals(smtp.messages, Nil)
  }

  test("a server that is not listening is a refusal, not a raise") {
    val closed = new ServerSocket(0)
    val port = closed.getLocalPort
    closed.close()
    val offline = new SmtpEmailPlugin(SmtpConfig("127.0.0.1", port, "desk@example.test", Duration.ofMillis(500), "client.example.test", "appointment.ics", None, SmtpSecurity.Plain))
    val outcome = offline.send(ada, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
  }

  test("a subject carrying a line break stays one header, so it cannot add another") {
    val injected = message.copy(subject = "Hello\r\nBcc: eve@example.test")
    assertEquals(plugin().send(ada, injected).unsafeRunSync(), DeliveryOutcome.Delivered)
    val received = smtp.messages.head
    assertEquals(received.header("bcc"), None)
    assert(received.header("subject").exists(_.startsWith("=?utf-8?B?")), received.headers.toString)
  }

  test("a sender that would break the envelope is a refusal, and nothing is sent") {
    val forged = new SmtpEmailPlugin(SmtpConfig(smtp.host, smtp.port, "desk@example.test>\r\nRCPT TO:<eve@example.test", Duration.ofSeconds(10), "client.example.test", "appointment.ics", None, SmtpSecurity.Plain))
    val outcome = forged.send(ada, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    assertEquals(smtp.messages, Nil)
  }

  test("a finished conversation leaves no socket open") {
    val os = java.lang.management.ManagementFactory.getOperatingSystemMXBean.asInstanceOf[com.sun.management.UnixOperatingSystemMXBean]
    val sender = plugin()
    val before = os.getOpenFileDescriptorCount
    (1 to 50).foreach(_ => assertEquals(sender.send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered))
    val opened = os.getOpenFileDescriptorCount - before
    assert(opened < 25, s"$opened descriptors stayed open after 50 conversations")
  }

  test("the plugin serves the email channel") {
    assertEquals(plugin().channel, Channel.Email)
  }

  test("a subject outside ascii travels as an encoded word, so a client reads it") {
    assertEquals(SmtpSession.encoded("Appointment confirmed"), "Appointment confirmed")
    assertEquals(SmtpSession.encoded("Termin bestätigt"), "=?utf-8?B?VGVybWluIGJlc3TDpHRpZ3Q=?=")
  }

  test("a long subject outside ascii is folded into words a client accepts, split between characters") {
    val subject = "Terminbestätigung für Grüße aus Zürich " * 4 + "😀"
    val words = SmtpSession.encoded(subject).split("\r\n ").toList
    assert(words.size > 1 && words.forall(_.length <= 75), words.toString)
    val decoded = words.map(word => new String(java.util.Base64.getDecoder.decode(word.stripPrefix("=?utf-8?B?").stripSuffix("?=")), "UTF-8"))
    assertEquals(decoded.mkString, subject)
  }

  test("a long subject arrives whole") {
    val subject = "Terminbestätigung für Grüße aus Zürich " * 4
    assertEquals(plugin().send(ada, message.copy(subject = subject)).unsafeRunSync(), DeliveryOutcome.Delivered)
    assert(smtp.decoded.head.contains(s"\"Subject\":\"$subject\""), smtp.decoded.head.take(600))
  }

  test("the attached calendar declares the method it carries, and REQUEST when it declares none") {
    assertEquals(SmtpSession.method(calendar), "CANCEL")
    assertEquals(SmtpSession.method("BEGIN:VCALENDAR\nEND:VCALENDAR"), "REQUEST")
  }

  test("a reply is read to its last line, and a reply without a code is a transport failure") {
    def read(text: String) = SmtpSession.reply(new java.io.BufferedReader(new java.io.StringReader(text)))
    assertEquals(read("250-mail.example.test\r\n250-8BITMIME\r\n250 AUTH PLAIN LOGIN\r\n"), SmtpReply(250, List("mail.example.test", "8BITMIME", "AUTH PLAIN LOGIN")))
    assertEquals(read("221\r\n"), SmtpReply(221, List("")))
    intercept[java.io.IOException](read("hello\r\n"))
    intercept[java.io.EOFException](read("250-more\r\n"))
  }

  test("a line that begins with a dot is doubled, so it is not read as the end of the message") {
    assertEquals(SmtpSession.escaped(".hidden"), "..hidden")
    assertEquals(SmtpSession.escaped("plain"), "plain")
  }
}
