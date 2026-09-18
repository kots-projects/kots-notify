package kots.notify.smtp

import cats.effect.unsafe.implicits.global
import kots.notify.{DeliveryOutcome, Recipient, RenderedMessage}
import munit.FunSuite

import java.io.BufferedReader
import java.io.InputStreamReader
import java.net.InetAddress
import java.net.ServerSocket
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.attribute.PosixFilePermissions
import java.time.Duration
import java.util.Base64

/** A mail server that asks who is sending, and a client that answers with the mechanism it offers. */
class SmtpAuthSpec extends FunSuite {

  private var smtp: MailServer = _

  override def beforeAll(): Unit = {
    val dir = Files.createTempDirectory("smtp-auth", PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwxr-xr-x")))
    Files.write(dir.resolve("users"), "ada:secret\n".getBytes(StandardCharsets.UTF_8))
    Files.setPosixFilePermissions(dir.resolve("users"), PosixFilePermissions.fromString("rw-r--r--"))
    smtp = MailServer.start(List("--smtp-auth-file", "/etc/mail/users", "--smtp-auth-allow-insecure"), Some(dir))
  }

  override def afterAll(): Unit = smtp.stop()

  override def beforeEach(context: BeforeEach): Unit = smtp.clear()

  private val message = RenderedMessage("Appointment confirmed", "See you on Friday.")

  private val ada = Recipient.email("ada@example.test").toOption.get

  private def plugin(credentials: Option[SmtpCredentials], port: Int = smtp.port): SmtpEmailPlugin =
    new SmtpEmailPlugin(
      SmtpConfig(smtp.host, port, "desk@example.test", Duration.ofSeconds(10), "client.example.test", "appointment.ics", credentials),
    )

  test("a client with the right credentials is let through, and its mail delivered") {
    assertEquals(plugin(Some(SmtpCredentials("ada", "secret"))).send(ada, message).unsafeRunSync(), DeliveryOutcome.Delivered)
    assertEquals(smtp.messages.size, 1)
  }

  test("a client with the wrong password is a refusal naming what the server answered") {
    val outcome = plugin(Some(SmtpCredentials("ada", "wrong"))).send(ada, message).unsafeRunSync()
    assert(outcome.toString.contains("535"), outcome.toString)
    assertEquals(smtp.messages, Nil)
  }

  test("a client without credentials is refused by a server that requires them") {
    val outcome = plugin(None).send(ada, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    assertEquals(smtp.messages, Nil)
  }

  test("the password never shows when the credentials are printed") {
    assert(!SmtpCredentials("ada", "secret").toString.contains("secret"))
    assert(!plugin(Some(SmtpCredentials("ada", "secret"))).toString.contains("secret"))
  }

  test("a server that offers only LOGIN is answered with the user and password in turn") {
    val server = new ServerSocket(0, 1, InetAddress.getLoopbackAddress)
    val heard = new java.util.concurrent.LinkedBlockingQueue[String]()
    val thread = new Thread(() => {
      val socket = server.accept()
      val in = new BufferedReader(new InputStreamReader(socket.getInputStream, StandardCharsets.US_ASCII))
      val out = socket.getOutputStream
      def say(text: String): Unit = out.write(s"$text\r\n".getBytes(StandardCharsets.US_ASCII))
      def hear(): String = { val line = in.readLine(); heard.add(line); line }
      say("220 ready")
      hear()
      say("250-scripted\r\n250 AUTH LOGIN")
      hear()
      say("334 VXNlcm5hbWU6")
      hear()
      say("334 UGFzc3dvcmQ6")
      hear()
      say("535 stop here")
      hear()
      say("221 bye")
      socket.close()
    })
    thread.setDaemon(true)
    thread.start()
    try {
      val outcome = plugin(Some(SmtpCredentials("ada", "secret")), server.getLocalPort).send(ada, message).unsafeRunSync()
      assert(outcome.toString.contains("535"), outcome.toString)
      val encode = (raw: String) => Base64.getEncoder.encodeToString(raw.getBytes(StandardCharsets.UTF_8))
      assertEquals(heard.poll(), "EHLO client.example.test")
      assertEquals(heard.poll(), "AUTH LOGIN")
      assertEquals(heard.poll(), encode("ada"))
      assertEquals(heard.poll(), encode("secret"))
    } finally server.close()
  }

  test("PLAIN is preferred, LOGIN taken when it is all there is, and none is a refusal") {
    assertEquals(SmtpSession.mechanism(List("SIZE 100", "AUTH LOGIN PLAIN")), Some("PLAIN"))
    assertEquals(SmtpSession.mechanism(List("AUTH=LOGIN")), Some("LOGIN"))
    assertEquals(SmtpSession.mechanism(List("AUTH CRAM-MD5")), None)
    assertEquals(SmtpSession.mechanism(List("8BITMIME")), None)
  }
}
