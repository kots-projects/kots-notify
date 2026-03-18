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
}
