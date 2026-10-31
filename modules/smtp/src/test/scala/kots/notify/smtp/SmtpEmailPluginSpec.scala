package kots.notify.smtp

import cats.effect.IO
import cats.syntax.all._
import kots.notify.{Channel, DeliveryOutcome, Recipient, RefusalKind, RenderedMessage}
import munit.CatsEffectSuite

import java.lang.management.ManagementFactory
import java.net.ServerSocket
import java.time.Duration
import java.time.Instant
import java.time.format.DateTimeFormatter
import java.time.temporal.ChronoUnit

/** Email over SMTP, one conversation per message, driven against a mail server in a container. */
class SmtpEmailPluginSpec extends CatsEffectSuite {

  private val server = ResourceSuiteLocalFixture("mail-server", MailServer.resource(List("--smtp-allowed-recipients", "^ada@")))

  override def munitFixtures = List(server)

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

  private val ada = TestConfig.ada

  private def plugin: SmtpEmailPlugin = new SmtpEmailPlugin(TestConfig.of(server().host, server().port))

  /** Sends to an emptied server and answers what it then holds. */
  private def sent(recipient: Recipient, message: RenderedMessage, via: SmtpEmailPlugin = plugin): IO[(DeliveryOutcome, List[ReceivedMail])] =
    server().clear *> via.send(recipient, message).product(server().messages)

  private def delivered(message: RenderedMessage): IO[ReceivedMail] =
    sent(ada, message).flatMap {
      case (DeliveryOutcome.Delivered, List(mail)) => IO.pure(mail)
      case other                                   => IO.raiseError(new AssertionError(s"not one delivered mail: $other"))
    }

  private def refused(kind: RefusalKind)(outcome: (DeliveryOutcome, List[ReceivedMail])): Unit = {
    assertEquals(TestConfig.kind(outcome._1), Some(kind), outcome._1.toString)
    assertEquals(outcome._2, Nil)
  }

  test("a delivered mail reaches the server with its recipient, sender, subject and body") {
    delivered(message).map { mail =>
      assertEquals(mail.header("to"), Some("<ada@example.test>"))
      assertEquals(mail.header("from"), Some("<desk@example.test>"))
      assertEquals(mail.header("subject"), Some("Appointment confirmed"))
      assert(mail.body.contains("Check-up with Dr A"), mail.body)
      assert(mail.body.contains("2026-10-02T09:00Z"), mail.body)
    }
  }

  test("a cancelled appointment's calendar part says CANCEL, under the configured file name") {
    delivered(message.copy(calendar = Some(calendar))).map { mail =>
      assert(mail.body.contains("method=CANCEL"), mail.body)
      assert(mail.body.contains("METHOD:CANCEL"), mail.body)
      assert(mail.body.contains("filename=\"appointment.ics\""), mail.body)
      assert(mail.header("content-type").exists(_.contains("boundary=\"=_")), mail.headers.toString)
    }
  }

  test("a mail is stamped with the moment it was sent and an id under the client's name") {
    IO.realTimeInstant.map(_.minusSeconds(1).truncatedTo(ChronoUnit.SECONDS)).flatMap { before =>
      (delivered(message), IO.realTimeInstant).mapN { (mail, after) =>
        val date = mail.header("date").map(DateTimeFormatter.RFC_1123_DATE_TIME.parse(_)).map(Instant.from)
        assert(date.exists(at => !at.isBefore(before) && !at.isAfter(after)), mail.headers.toString)
        assert(mail.header("message-id").exists(_.matches("<[0-9a-f-]{36}@client\\.example\\.test>")), mail.headers.toString)
      }
    }
  }

  test("a body outside ascii, with a line longer than a server allows, arrives as it was written") {
    val long = "Grüße aus Zürich. " * 120
    (delivered(message.copy(body = s"Hallo Ada,\n$long\n.")), server().decoded).mapN { (mail, decoded) =>
      assertEquals(mail.header("content-transfer-encoding"), Some("quoted-printable"))
      assert(mail.body.split("\r\n").forall(_.length <= 76), mail.body)
      assert(decoded.head.contains(long.trim), decoded.head.take(400))
    }
  }

  test("a long subject outside ascii arrives whole") {
    val subject = "Terminbestätigung für Grüße aus Zürich " * 4
    (delivered(message.copy(subject = subject)) *> server().decoded).map { decoded =>
      assert(decoded.head.contains(s"\"Subject\":\"$subject\""), decoded.head.take(600))
    }
  }

  test("the client greets the server with the name it is configured with") {
    delivered(message).map(mail => assert(mail.header("received").exists(_.contains("client.example.test")), mail.headers.toString))
  }

  test("a line that begins with a dot arrives whole, not as the end of the message") {
    delivered(message.copy(body = "first\n.second\n.")).map(mail => assert(mail.body.contains("first\r\n.second\r\n."), mail.body))
  }

  test("a subject carrying a line break stays one header, so it cannot add another") {
    delivered(message.copy(subject = "Hello\r\nBcc: eve@example.test")).map { mail =>
      assertEquals(mail.header("bcc"), None)
      assert(mail.header("subject").exists(_.startsWith("=?utf-8?B?")), mail.headers.toString)
    }
  }

  test("a recipient the server refuses is a refusal of the recipient, not a delivery") {
    sent(Recipient.email("nobody@example.test").fold(sys.error, identity), message).map(refused(RefusalKind.Recipient))
  }

  test("a sender that would break the envelope is refused here, and nothing is sent") {
    val forged = new SmtpEmailPlugin(TestConfig.of(server().host, server().port).copy(from = "desk@example.test>\r\nRCPT TO:<eve@example.test"))
    sent(ada, message, forged).map(refused(RefusalKind.Local))
  }

  test("a server that is not listening is unreachable, not a raise") {
    val port = IO.blocking {
      val closed = new ServerSocket(0)
      try closed.getLocalPort
      finally closed.close()
    }
    port.flatMap { free =>
      new SmtpEmailPlugin(TestConfig.of("127.0.0.1", free).copy(timeout = Duration.ofMillis(500))).send(ada, message)
    }.map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  private def scripted(replies: String*): IO[DeliveryOutcome] =
    ScriptedSmtp.resource(replies.toList).use { server =>
      new SmtpEmailPlugin(TestConfig.of("127.0.0.1", server.port).copy(timeout = Duration.ofMillis(500))).send(ada, message)
    }

  test("a server that never greets is unreachable once the timeout passes") {
    scripted().map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a server that hangs up mid-conversation is unreachable") {
    scripted("220 ready").map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a server that answers no reply code is unreachable") {
    scripted("220 ready", "hello").map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a recipient refused by reply code is a refusal of the recipient") {
    scripted("220 ready", "250 scripted", "250 sender ok", "550 no such user")
      .map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Recipient), outcome.toString))
  }

  test("a message the server refuses after its text is refused by the remote") {
    scripted("220 ready", "250 scripted", "250 sender ok", "250 recipient ok", "354 go on", "554 message refused")
      .map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote), outcome.toString))
  }

  test("a server that greets with 421 is unreachable") {
    scripted("421 shutting down").map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a 421 answer to the recipient is unreachable, not a refused recipient") {
    scripted("220 ready", "250 scripted", "250 sender ok", "421 shutting down")
      .map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a 451 answer to the recipient is refused by the remote, not a refused recipient") {
    scripted("220 ready", "250 scripted", "250 sender ok", "451 try again later")
      .map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote), outcome.toString))
  }

  test("a reply whose lines carry two codes is unreachable, like a reply with none") {
    scripted("220 ready", "250-scripted\r\n251 odd")
      .map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a sender the server refuses is refused by the remote") {
    scripted("220 ready", "250 scripted", "550 sender refused")
      .map(outcome => assertEquals(TestConfig.kind(outcome), Some[RefusalKind](RefusalKind.Remote), outcome.toString))
  }

  test("a finished conversation leaves no socket open") {
    val descriptors = IO(ManagementFactory.getOperatingSystemMXBean.asInstanceOf[com.sun.management.UnixOperatingSystemMXBean].getOpenFileDescriptorCount)
    val sender = plugin
    (descriptors, sender.send(ada, message).replicateA(50), descriptors).mapN { (before, outcomes, after) =>
      assert(outcomes.forall(_ == DeliveryOutcome.Delivered), outcomes.toString)
      assert(after - before < 25, s"${after - before} descriptors stayed open after 50 conversations")
    }
  }


  test("a refused or failed conversation leaves no socket open") {
    val refusing = new SmtpEmailPlugin(TestConfig.of(server().host, server().port))
    val nobody = Recipient.email("nobody@example.test").fold(sys.error, identity)
    val unreachable = IO.blocking {
      val closed = new ServerSocket(0)
      try closed.getLocalPort
      finally closed.close()
    }.flatMap(free => new SmtpEmailPlugin(TestConfig.of("127.0.0.1", free).copy(timeout = Duration.ofMillis(500))).send(ada, message))
    (TestConfig.leftOpen(refusing.send(nobody, message), 50), TestConfig.leftOpen(unreachable, 50)).tupled.map { case ((refused, kept), (failed, held)) =>
      assert((refused ++ failed).forall(_.isInstanceOf[DeliveryOutcome.Refused]), (refused ++ failed).toString)
      assert(kept < 25, s"$kept descriptors stayed open after 50 refusals")
      assert(held < 25, s"$held descriptors stayed open after 50 failed connections")
    }
  }
  test("the plugin serves the email channel") {
    assertEquals(plugin.channel, Channel.Email)
  }
}
