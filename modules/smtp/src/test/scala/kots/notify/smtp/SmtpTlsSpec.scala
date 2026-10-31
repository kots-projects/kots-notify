package kots.notify.smtp

import cats.effect.IO
import cats.syntax.all._
import kots.notify.{DeliveryOutcome, RefusalKind, RenderedMessage}
import munit.CatsEffectSuite

import javax.net.ssl.SSLContext
import scala.concurrent.duration.Duration
import scala.concurrent.duration.DurationInt

/** Mail sent over a conversation upgraded by STARTTLS, or encrypted from its first byte. */
class SmtpTlsSpec extends CatsEffectSuite {

  override def munitIOTimeout: Duration = 2.minutes

  /** A trusted certificate, and a server requiring STARTTLS and one requiring TLS. */
  private val servers = ResourceSuiteLocalFixture(
    "mail-servers",
    for {
      certificate <- TestCertificate.resource
      tls = List("--smtp-tls-cert", "/etc/mail/cert.pem", "--smtp-tls-key", "/etc/mail/key.pem")
      both <- (
        MailServer.resource(tls :+ "--smtp-require-starttls", Some(certificate.dir)),
        MailServer.resource(tls :+ "--smtp-require-tls", Some(certificate.dir)),
      ).parTupled
      (upgraded, encrypted) = both
    } yield (certificate, upgraded, encrypted),
  )

  override def munitFixtures = List(servers)

  private def certificate = servers()._1
  private def upgraded = servers()._2
  private def encrypted = servers()._3

  private val message = RenderedMessage("Appointment confirmed", "See you on Friday.")

  private def sent(server: MailServer, security: SmtpSecurity): IO[(DeliveryOutcome, List[ReceivedMail])] =
    server.clear *>
      new SmtpEmailPlugin(TestConfig.of(server.host, server.port).copy(security = security)).send(TestConfig.ada, message).product(server.messages)

  test("a conversation upgraded by STARTTLS delivers the mail") {
    sent(upgraded, SmtpSecurity.StartTls(certificate.context)).map { case (outcome, held) =>
      assertEquals(outcome, DeliveryOutcome.Delivered)
      assertEquals(held.size, 1)
    }
  }

  test("a conversation encrypted from its first byte delivers the mail") {
    sent(encrypted, SmtpSecurity.Tls(certificate.context)).map { case (outcome, held) =>
      assertEquals(outcome, DeliveryOutcome.Delivered)
      assertEquals(held.size, 1)
    }
  }

  test("a server whose certificate is not trusted is unreachable, and nothing is sent") {
    sent(upgraded, SmtpSecurity.StartTls(SSLContext.getDefault)).map { case (outcome, held) =>
      assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString)
      assertEquals(held, Nil)
    }
  }

  test("a client in the clear is refused by a server that requires STARTTLS") {
    sent(upgraded, SmtpSecurity.Plain).map { case (outcome, held) =>
      assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote), outcome.toString)
      assertEquals(held, Nil)
    }
  }

  test("a server that does not offer STARTTLS is left before anything is sent in the clear") {
    ScriptedSmtp.resource(List("220 ready", "250-scripted\r\n250 8BITMIME")).use { scripted =>
      val config = TestConfig.of("127.0.0.1", scripted.port).copy(security = SmtpSecurity.StartTls(certificate.context))
      new SmtpEmailPlugin(config).send(TestConfig.ada, message).product(scripted.lines).map { case (outcome, lines) =>
        assert(outcome.toString.contains("STARTTLS"), outcome.toString)
        assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote))
        assertEquals(lines, List("EHLO client.example.test", "QUIT"))
      }
    }
  }

  test("a refused upgrade or a refusal in the clear leaves no socket open") {
    val untrusted = new SmtpEmailPlugin(TestConfig.of(upgraded.host, upgraded.port).copy(security = SmtpSecurity.StartTls(SSLContext.getDefault)))
    val clear = new SmtpEmailPlugin(TestConfig.of(upgraded.host, upgraded.port))
    (TestConfig.leftOpen(untrusted.send(TestConfig.ada, message), 30), TestConfig.leftOpen(clear.send(TestConfig.ada, message), 30)).tupled.map {
      case ((refused, kept), (plain, held)) =>
        assert((refused ++ plain).forall(_.isInstanceOf[DeliveryOutcome.Refused]), (refused ++ plain).toString)
        assert(kept < 15, s"$kept descriptors stayed open after 30 untrusted upgrades")
        assert(held < 15, s"$held descriptors stayed open after 30 refusals in the clear")
    }
  }
}
