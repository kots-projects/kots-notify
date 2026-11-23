package kots.notify.smtp

import kots.notify.RenderedMessage

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import java.util.Base64
import java.util.UUID

/** What makes one mail unique: when it was sent, its id, and its part boundary. */
private[smtp] final case class SmtpStamp(sent: Instant, id: UUID, boundary: UUID)

/** Who a mail is from and to, and the names it carries. */
private[smtp] final case class SmtpEnvelope(from: String, recipient: String, client: String, attachment: String)

/** A mail as the lines DATA carries, built without effects. */
private[smtp] object SmtpMail {

  /** Every line of the mail, dot-stuffed, ended by the lone dot. */
  def lines(envelope: SmtpEnvelope, message: RenderedMessage, stamp: SmtpStamp): List[String] = {
    val headers = List(
      s"Date: ${date(stamp.sent)}",
      s"Message-ID: <${stamp.id}@${envelope.client}>",
      s"From: <${envelope.from}>",
      s"To: <${envelope.recipient}>",
      s"Subject: ${encoded(message.subject)}",
      "MIME-Version: 1.0",
    )
    val content = message.calendar match {
      case None => text(message.body)
      case Some(calendar) =>
        val boundary = s"=_${stamp.boundary}"
        List(s"""Content-Type: multipart/mixed; boundary="$boundary"""", "", s"--$boundary") ++
          text(message.body) ++
          List("", s"--$boundary") ++
          invitation(calendar, envelope.attachment) ++
          List("", s"--$boundary--")
    }
    (headers ++ content).map(escaped) :+ "."
  }

  val Quoted = "Content-Transfer-Encoding: quoted-printable"

  private def text(body: String): List[String] =
    List("Content-Type: text/plain; charset=utf-8", Quoted, "") ++ body.linesIterator.toList.flatMap(quoted)

  private def invitation(calendar: String, attachment: String): List[String] =
    List(
      s"""Content-Type: text/calendar; charset=utf-8; method=${method(calendar)}; name="$attachment"""",
      s"""Content-Disposition: attachment; filename="$attachment"""",
      Quoted,
      "",
    ) ++ calendar.linesIterator.toList.flatMap(quoted)

  /** The moment a mail was sent, as its Date header carries it. */
  def date(sent: Instant): String = DateTimeFormatter.RFC_1123_DATE_TIME.format(sent.atZone(ZoneOffset.UTC))

  def base64(raw: String): String = Base64.getEncoder.encodeToString(raw.getBytes(StandardCharsets.UTF_8))

  /** One line quoted-printable, broken softly so no encoded line exceeds 76 characters. */
  def quoted(line: String): List[String] = {
    val bytes = line.getBytes(StandardCharsets.UTF_8)
    val tokens = bytes.indices.map { index =>
      val octet = bytes(index) & 0xff
      val blank = octet == ' '.toInt || octet == '\t'.toInt
      if ((octet >= 33 && octet <= 126 && octet != '='.toInt) || (blank && index < bytes.length - 1)) octet.toChar.toString
      else f"=$octet%02X"
    }
    tokens
      .foldLeft(List("")) { (held, token) =>
        if (held.head.length + token.length <= 75) (held.head + token) :: held.tail
        else token :: s"${held.head}=" :: held.tail
      }
      .reverse
  }

  def escaped(line: String): String = if (line.startsWith(".")) s".$line" else line

  /** The method the attached calendar declares, REQUEST when it declares none. */
  def method(calendar: String): String =
    calendar.linesIterator
      .map(_.trim)
      .find(_.startsWith("METHOD:"))
      .map(_.dropWhile(_ != ':').drop(1).trim)
      .filter(_.nonEmpty)
      .getOrElse(DefaultMethod)

  /** A subject as encoded words of at most 75 characters, folded, split between characters. */
  def encoded(subject: String): String =
    if (
      subject.length <= PlainOctets &&
      !subject.contains("=?") &&
      subject.forall(character => character.toInt < 128 && !character.isControl)
    ) subject
    else
      subject.codePoints.toArray.toList
        .map(point => new String(Character.toChars(point)))
        .foldLeft(List("")) { (held, character) =>
          if ((held.head + character).getBytes(StandardCharsets.UTF_8).length <= WordOctets) (held.head + character) :: held.tail
          else character :: held
        }
        .reverse
        .map(chunk => s"=?utf-8?B?${base64(chunk)}?=")
        .mkString("\r\n ")

  /** The method RFC 5546 assumes when a calendar names none. */
  private val DefaultMethod = "REQUEST"

  /** The octets one encoded word carries: 45 encode to 60 characters, 72 with the markers. */
  private val WordOctets = 45

  private val PlainOctets = 989
}
