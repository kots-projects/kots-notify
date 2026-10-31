package kots.notify.smtp

import cats.effect.IO
import kots.notify.{DeliveryOutcome, RefusalKind, RenderedMessage}
import munit.CatsEffectSuite

/** A mail server that asks who is sending, and a client that answers with the mechanism it offers. */
class SmtpAuthSpec extends CatsEffectSuite {

  private val server = ResourceSuiteLocalFixture(
    "mail-server",
    TestDirectory
      .resource(Map("users" -> "ada:secret\n"))
      .flatMap(dir => MailServer.resource(List("--smtp-auth-file", "/etc/mail/users", "--smtp-auth-allow-insecure"), Some(dir))),
  )

  override def munitFixtures = List(server)

  private val message = RenderedMessage("Appointment confirmed", "See you on Friday.")

  private def send(credentials: Option[SmtpCredentials], port: Int = server().port): IO[DeliveryOutcome] =
    new SmtpEmailPlugin(TestConfig.of(server().host, port).copy(credentials = credentials)).send(TestConfig.ada, message)

  test("a client with the right credentials is let through, and its mail delivered") {
    (server().clear *> send(Some(SmtpCredentials("ada", "secret"))).product(server().messages)).map { case (outcome, held) =>
      assertEquals(outcome, DeliveryOutcome.Delivered)
      assertEquals(held.size, 1)
    }
  }

  test("a client with the wrong password is a refusal naming what the server answered") {
    (server().clear *> send(Some(SmtpCredentials("ada", "wrong"))).product(server().messages)).map { case (outcome, held) =>
      assert(outcome.toString.contains("535"), outcome.toString)
      assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Credentials))
      assertEquals(held, Nil)
    }
  }

  test("a client without credentials is refused by a server that requires them") {
    (server().clear *> send(None).product(server().messages)).map { case (outcome, held) =>
      assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote), outcome.toString)
      assertEquals(held, Nil)
    }
  }

  test("the password never shows when the credentials or the config are printed") {
    val credentials = SmtpCredentials("ada", "secret")
    assert(!credentials.toString.contains("secret"))
    assert(!TestConfig.of("127.0.0.1", 25).copy(credentials = Some(credentials)).toString.contains("secret"))
  }

  test("a server that offers only LOGIN is answered with the user and password in turn") {
    ScriptedSmtp.resource(List("220 ready", "250-scripted\r\n250 AUTH LOGIN", "334 VXNlcm5hbWU6", "334 UGFzc3dvcmQ6", "535 stop here")).use {
      scripted =>
        send(Some(SmtpCredentials("ada", "secret")), scripted.port).product(scripted.lines).map { case (outcome, lines) =>
          assert(outcome.toString.contains("535"), outcome.toString)
          assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Credentials))
          assertEquals(lines, List("EHLO client.example.test", "AUTH LOGIN", SmtpMail.base64("ada"), SmtpMail.base64("secret"), "QUIT"))
        }
    }
  }

  private def answered(reply: String): IO[DeliveryOutcome] =
    ScriptedSmtp.resource(List("220 ready", "250-scripted\r\n250 AUTH PLAIN", reply)).use(scripted => send(Some(SmtpCredentials("ada", "secret")), scripted.port))

  test("a 535 answer to the login is refused credentials") {
    answered("535 bad credentials").map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Credentials), outcome.toString))
  }

  test("a 421 answer to the login is unreachable, not refused credentials") {
    answered("421 shutting down").map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a 454 answer to the login is refused by the remote, not refused credentials") {
    answered("454 try again later").map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote), outcome.toString))
  }

  test("a refused login leaves no socket open") {
    TestConfig.leftOpen(send(Some(SmtpCredentials("ada", "wrong"))), 30).map { case (outcomes, kept) =>
      assert(outcomes.forall(_.isInstanceOf[DeliveryOutcome.Refused]), outcomes.toString)
      assert(kept < 15, s"$kept descriptors stayed open after 30 refused logins")
    }
  }
}
