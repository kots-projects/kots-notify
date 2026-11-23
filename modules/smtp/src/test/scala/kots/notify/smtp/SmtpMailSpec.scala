package kots.notify.smtp

import kots.notify.RenderedMessage
import munit.FunSuite

import java.time.Instant
import java.util.UUID

/** A mail rendered to the lines DATA carries, with no server and no clock. */
class SmtpMailSpec extends FunSuite {

  private val stamp = SmtpStamp(
    Instant.parse("2026-10-02T09:00:00Z"),
    UUID.fromString("00000000-0000-0000-0000-000000000001"),
    UUID.fromString("00000000-0000-0000-0000-000000000002"),
  )

  private val envelope = SmtpEnvelope("desk@example.test", "ada@example.test", "client.example.test", "appointment.ics")

  test("a plain mail is its headers, a blank line, its quoted text and the lone dot") {
    assertEquals(
      SmtpMail.lines(envelope, RenderedMessage("Hello", "Hi Ada,\n.see you"), stamp),
      List(
        "Date: Fri, 2 Oct 2026 09:00:00 GMT",
        "Message-ID: <00000000-0000-0000-0000-000000000001@client.example.test>",
        "From: <desk@example.test>",
        "To: <ada@example.test>",
        "Subject: Hello",
        "MIME-Version: 1.0",
        "Content-Type: text/plain; charset=utf-8",
        SmtpMail.Quoted,
        "",
        "Hi Ada,",
        "..see you",
        ".",
      ),
    )
  }

  test("a mail with a calendar is two parts under the stamped boundary") {
    val lines = SmtpMail.lines(envelope, RenderedMessage("Hello", "Hi", Some("BEGIN:VCALENDAR\nMETHOD:CANCEL\nEND:VCALENDAR")), stamp)
    val boundary = "=_00000000-0000-0000-0000-000000000002"
    assert(lines.contains(s"""Content-Type: multipart/mixed; boundary="$boundary""""), lines.toString)
    assertEquals(lines.count(_ == s"--$boundary"), 2)
    assert(lines.contains("""Content-Type: text/calendar; charset=utf-8; method=CANCEL; name="appointment.ics""""), lines.toString)
    assertEquals(lines.takeRight(2), List(s"--$boundary--", "."))
  }

  test("a line is quoted where it must be, and broken softly before it grows too long") {
    assertEquals(SmtpMail.quoted("plain text"), List("plain text"))
    assertEquals(SmtpMail.quoted("Grüße = 1 "), List("Gr=C3=BC=C3=9Fe =3D 1=20"))
    val broken = SmtpMail.quoted("x" * 200)
    assert(broken.forall(_.length <= 76), broken.toString)
    assertEquals(broken.map(_.stripSuffix("=")).mkString, "x" * 200)
  }

  test("a subject outside ascii travels as an encoded word, so a client reads it") {
    assertEquals(SmtpMail.encoded("Appointment confirmed"), "Appointment confirmed")
    assertEquals(SmtpMail.encoded("Termin bestätigt"), "=?utf-8?B?VGVybWluIGJlc3TDpHRpZ3Q=?=")
  }

  test("a long subject outside ascii is folded into words a client accepts, split between characters") {
    val subject = "Terminbestätigung für Grüße aus Zürich " * 4 + "😀"
    val words = SmtpMail.encoded(subject).split("\r\n ").toList
    assert(words.size > 1 && words.forall(_.length <= 75), words.toString)
    val decoded = words.map(word => new String(java.util.Base64.getDecoder.decode(word.stripPrefix("=?utf-8?B?").stripSuffix("?=")), "UTF-8"))
    assertEquals(decoded.mkString, subject)
  }

  test("an ascii subject that looks like an encoded word is encoded, so a client does not read it as one") {
    val subject = "Free =?utf-8?B?RlJFRQ==?= offer"
    val words = SmtpMail.encoded(subject).split("\r\n ").toList
    assert(words.forall(word => word.startsWith("=?utf-8?B?") && word.endsWith("?=")), words.toString)
    val decoded = words.map(word => new String(java.util.Base64.getDecoder.decode(word.stripPrefix("=?utf-8?B?").stripSuffix("?=")), "UTF-8"))
    assertEquals(decoded.mkString, subject)
  }

  test("a long ascii subject is folded into words, so no header line outgrows the limit a server reads") {
    val subject = "appointment reminder " * 60
    val words = SmtpMail.encoded(subject).split("\r\n ").toList
    assert(words.size > 1 && words.forall(_.length <= 75), words.toString)
    val decoded = words.map(word => new String(java.util.Base64.getDecoder.decode(word.stripPrefix("=?utf-8?B?").stripSuffix("?=")), "UTF-8"))
    assertEquals(decoded.mkString, subject)
  }

  test("a plain ascii subject stays plain only while the header line fits the limit a server reads") {
    assertEquals(SmtpMail.encoded("y" * 989), "y" * 989)
    assertNotEquals(SmtpMail.encoded("y" * 990), "y" * 990)
  }

  test("the attached calendar declares the method it carries, and REQUEST when it declares none") {
    assertEquals(SmtpMail.method("BEGIN:VCALENDAR\nMETHOD:CANCEL\nEND:VCALENDAR"), "CANCEL")
    assertEquals(SmtpMail.method("BEGIN:VCALENDAR\nEND:VCALENDAR"), "REQUEST")
  }

  test("a line that begins with a dot is doubled, so it is not read as the end of the message") {
    assertEquals(SmtpMail.escaped(".hidden"), "..hidden")
    assertEquals(SmtpMail.escaped("plain"), "plain")
  }
}
