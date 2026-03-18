package kots.notify.smtp

import cats.effect.unsafe.implicits.global
import kots.notify.{DeliveryOutcome, Recipient, RenderedMessage}
import munit.FunSuite

import java.time.Duration
import javax.net.ssl.SSLContext

/** Mail sent over a conversation upgraded by STARTTLS, or encrypted from its first byte. */
class SmtpTlsSpec extends FunSuite {

  private var certificate: TestCertificate = _
  private var upgraded: MailServer = _
  private var implicitly: MailServer = _

  override def beforeAll(): Unit = {
    certificate = TestCertificate.create()
    val tls = List("--smtp-tls-cert", "/etc/mail/cert.pem", "--smtp-tls-key", "/etc/mail/key.pem")
    upgraded = MailServer.start(tls :+ "--smtp-require-starttls", Some(certificate.dir))
    implicitly = MailServer.start(tls :+ "--smtp-require-tls", Some(certificate.dir))
  }

  override def afterAll(): Unit = {
    upgraded.stop()
    implicitly.stop()
  }

  private val message = RenderedMessage("Appointment confirmed", "See you on Friday.")

  private val ada = Recipient.email("ada@example.test").toOption.get

  private def plugin(host: String, port: Int, security: SmtpSecurity): SmtpEmailPlugin =
    new SmtpEmailPlugin(
      SmtpConfig(host, port, "desk@example.test", Duration.ofSeconds(10), "client.example.test", "appointment.ics", None, security),
    )

  test("a conversation upgraded by STARTTLS delivers the mail") {
    upgraded.clear()
    assertEquals(plugin(upgraded.host, upgraded.port, SmtpSecurity.StartTls(certificate.context)).send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered)
    assertEquals(upgraded.messages.size, 1)
  }

  test("a conversation encrypted from its first byte delivers the mail") {
    implicitly.clear()
    assertEquals(plugin(implicitly.host, implicitly.port, SmtpSecurity.Tls(certificate.context)).send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered)
    assertEquals(implicitly.messages.size, 1)
  }

  test("a server whose certificate is not trusted is a refusal, and nothing is sent") {
    upgraded.clear()
    val outcome = plugin(upgraded.host, upgraded.port, SmtpSecurity.StartTls(SSLContext.getDefault)).send(ada, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    assertEquals(upgraded.messages, Nil)
  }

  test("a client in the clear is refused by a server that requires STARTTLS") {
    upgraded.clear()
    val outcome = plugin(upgraded.host, upgraded.port, SmtpSecurity.Plain).send(ada, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    assertEquals(upgraded.messages, Nil)
  }

  test("a server that does not offer STARTTLS is left before anything is sent in the clear") {
    val server = new ScriptedSmtp(List("220 ready", "250-scripted\r\n250 8BITMIME"))
    try {
      val outcome = plugin("127.0.0.1", server.port, SmtpSecurity.StartTls(certificate.context)).send(ada, message).unsafeRunSync()
      assert(outcome.toString.contains("STARTTLS"), outcome.toString)
      assertEquals(server.lines, List("EHLO client.example.test", "QUIT"))
    } finally server.stop()
  }
}
