package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all._
import kots.notify.{Channel, DeliveryOutcome, NotificationPlugin, Recipient, RenderedMessage}

import java.io.BufferedReader
import java.io.InputStreamReader
import java.io.PrintWriter
import java.net.InetSocketAddress
import java.net.Socket
import java.nio.charset.StandardCharsets
import java.time.Duration

/** Where the mail server is, who the mail is from, the name the client greets with, and the calendar file name. */
final case class SmtpConfig(host: String, port: Int, from: String, timeout: Duration, client: String, attachment: String)

/** One SMTP conversation: the greeting, one message, and the codes the server answers. */
private final class SmtpSession(config: SmtpConfig) {

  private val socket = new Socket
  private lazy val reader = new BufferedReader(new InputStreamReader(socket.getInputStream, StandardCharsets.UTF_8))
  private lazy val writer = new PrintWriter(socket.getOutputStream, true, StandardCharsets.UTF_8)

  def connect(from: String): IO[Unit] =
    IO.blocking {
      socket.connect(new InetSocketAddress(config.host, config.port), config.timeout.toMillis.toInt)
      socket.setSoTimeout(config.timeout.toMillis.toInt)
      ()
    } *> read(220) *> command(s"EHLO ${config.client}", 250) *> command(s"MAIL FROM:<$from>", 250)

  def to(address: String): IO[Unit] = command(s"RCPT TO:<$address>", 250)

  def data(from: String, recipient: String, message: RenderedMessage): IO[Unit] =
    command("DATA", 354) *> IO.blocking {
      SmtpSession.line(writer, s"From: <$from>")
      SmtpSession.line(writer, s"To: <$recipient>")
      SmtpSession.line(writer, s"Subject: ${SmtpSession.encoded(message.subject)}")
      SmtpSession.line(writer, "MIME-Version: 1.0")
      message.calendar match {
        case None =>
          SmtpSession.line(writer, "Content-Type: text/plain; charset=utf-8")
          SmtpSession.line(writer, "")
          message.body.linesIterator.foreach(line => SmtpSession.line(writer, SmtpSession.escaped(line)))
        case Some(calendar) =>
          val boundary = s"=_${java.util.UUID.randomUUID().toString}"
          SmtpSession.line(writer, s"""Content-Type: multipart/mixed; boundary="$boundary"""")
          SmtpSession.line(writer, "")
          SmtpSession.line(writer, s"--$boundary")
          SmtpSession.line(writer, "Content-Type: text/plain; charset=utf-8")
          SmtpSession.line(writer, "")
          message.body.linesIterator.foreach(line => SmtpSession.line(writer, SmtpSession.escaped(line)))
          SmtpSession.line(writer, "")
          SmtpSession.line(writer, s"--$boundary")
          SmtpSession.line(
            writer,
            s"""Content-Type: text/calendar; charset=utf-8; method=${SmtpSession.method(calendar)}; name="${config.attachment}"""",
          )
          SmtpSession.line(writer, s"""Content-Disposition: attachment; filename="${config.attachment}"""")
          SmtpSession.line(writer, "")
          calendar.linesIterator.foreach(line => SmtpSession.line(writer, SmtpSession.escaped(line)))
          SmtpSession.line(writer, "")
          SmtpSession.line(writer, s"--$boundary--")
      }
      SmtpSession.line(writer, ".")
      writer.flush()
      ()
    } *> read(250)

  def quit(): IO[Unit] = command("QUIT", 221).attempt.void *> IO.blocking(socket.close())

  private def command(line: String, expected: Int): IO[Unit] =
    IO.blocking { SmtpSession.line(writer, line) } *> read(expected)

  private def read(expected: Int): IO[Unit] =
    IO.blocking {
      val line = readReply()
      if (!line.startsWith(expected.toString)) sys.error(s"smtp answered $line, expected $expected")
    }

  private def readReply(): String = {
    val builder = new StringBuilder
    var line = reader.readLine()
    while (line != null && line.length >= 4 && line.charAt(3) == '-') {
      builder.append(line).append('\n')
      line = reader.readLine()
    }
    if (line != null) builder.append(line).append('\n')
    builder.toString
  }
}

private object SmtpSession {

  /** Every line of an smtp conversation ends in crlf: a server reads a bare lf as part of the line
    * it is still waiting for, and waits for the end of the message that never arrives. */
  val End = "\r\n"

  def line(writer: PrintWriter, text: String): Unit = {
    writer.print(text + End)
    writer.flush()
  }

  def escaped(line: String): String = if (line.startsWith(".")) s".$line" else line

  /** The method the attached calendar declares, which the part must name for a mail client to act on it. */
  def method(calendar: String): String =
    calendar.linesIterator
      .map(_.trim)
      .find(_.startsWith("METHOD:"))
      .map(_.dropWhile(_ != ':').drop(1).trim)
      .filter(_.nonEmpty)
      .getOrElse("REQUEST")

  def encoded(subject: String): String =
    if (subject.forall(character => character.toInt < 128 && !character.isControl)) subject
    else {
      val bytes = subject.getBytes(StandardCharsets.UTF_8)
      s"=?utf-8?B?${java.util.Base64.getEncoder.encodeToString(bytes)}?="
    }
}

/** Email over SMTP, one conversation per message. */
final class SmtpEmailPlugin(config: SmtpConfig) extends NotificationPlugin[IO] {

  def channel: Channel = Channel.Email

  def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    Recipient.email(config.from) match {
      case Left(reason) => IO.pure(DeliveryOutcome.Refused(s"smtp sender is not an address: $reason"))
      case Right(from)  => deliver(from.address, recipient, message)
    }

  private def deliver(from: String, recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] =
    session.use(s => s.connect(from) *> s.to(recipient.address) *> s.data(from, recipient.address, message))
      .attempt
      .map {
        case Right(_)                        => DeliveryOutcome.Delivered
        case Left(error: java.io.IOException) => DeliveryOutcome.Refused(s"smtp transport failed: ${error.getMessage}")
        case Left(error: RuntimeException)   => DeliveryOutcome.Refused(s"smtp refused the message: ${error.getMessage}")
        case Left(error)                     => DeliveryOutcome.Refused(s"smtp failed: ${error.getMessage}")
      }

  private def session: Resource[IO, SmtpSession] =
    Resource.make(IO(new SmtpSession(config)))(s => s.quit())
}