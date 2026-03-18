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
import javax.net.ssl.SSLContext
import javax.net.ssl.SSLSocket

/** A login whose password never shows when printed. */
final case class SmtpCredentials(user: String, password: String) {
  override def toString: String = s"SmtpCredentials($user, ***)"
}

/** How a conversation is protected: in the clear, upgraded, or encrypted from the start. */
sealed abstract class SmtpSecurity extends Product with Serializable

object SmtpSecurity {

  case object Plain extends SmtpSecurity

  final case class StartTls(context: SSLContext) extends SmtpSecurity

  final case class Tls(context: SSLContext) extends SmtpSecurity
}

/** Where the server is, who sends, and how the client introduces itself. */
final case class SmtpConfig(
    host: String,
    port: Int,
    from: String,
    timeout: Duration,
    client: String,
    attachment: String,
    credentials: Option[SmtpCredentials],
    security: SmtpSecurity,
)

/** One reply: its code and the text of each of its lines. */
private final case class SmtpReply(code: Int, lines: List[String]) {
  override def toString: String = lines.map(line => s"$code $line").mkString(" / ")
}

/** The reply codes a client acts on. */
private object SmtpCode {
  val Ready = 220
  val Closing = 221
  val Authenticated = 235
  val Ok = 250
  val Challenge = 334
  val StartInput = 354
}

/** One SMTP conversation: the greeting, one message, and the codes the server answers. */
private final class SmtpSession(config: SmtpConfig) {

  private val plain = new Socket
  private var socket: Socket = plain
  private var reader: BufferedReader = _
  private var writer: PrintWriter = _

  def connect(from: String): IO[Unit] =
    open *> expect(SmtpCode.Ready) *> greet.flatMap(secure).flatMap(extensions => config.credentials.traverse_(login(_, extensions))) *>
      command(s"MAIL FROM:<$from>", SmtpCode.Ok).void

  private def open: IO[Unit] =
    IO.blocking {
      plain.connect(new InetSocketAddress(config.host, config.port), config.timeout.toMillis.toInt)
      plain.setSoTimeout(config.timeout.toMillis.toInt)
      config.security match {
        case SmtpSecurity.Tls(context) => attach(wrap(context))
        case _                         => attach(plain)
      }
    }

  private def greet: IO[List[String]] = command(s"EHLO ${config.client}", SmtpCode.Ok).map(_.lines.drop(1))

  private def secure(extensions: List[String]): IO[List[String]] =
    config.security match {
      case SmtpSecurity.StartTls(context) if extensions.exists(_.equalsIgnoreCase("STARTTLS")) =>
        command("STARTTLS", SmtpCode.Ready) *> IO.blocking(attach(wrap(context))) *> greet
      case SmtpSecurity.StartTls(_) =>
        IO.raiseError(new IllegalStateException(s"smtp offers no STARTTLS: ${extensions.mkString(", ")}"))
      case _ => IO.pure(extensions)
    }

  private def wrap(context: SSLContext): Socket = {
    val tls = context.getSocketFactory.createSocket(plain, config.host, config.port, true).asInstanceOf[SSLSocket]
    val parameters = tls.getSSLParameters
    parameters.setEndpointIdentificationAlgorithm("HTTPS")
    tls.setSSLParameters(parameters)
    tls.startHandshake()
    tls
  }

  private def attach(connected: Socket): Unit = {
    socket = connected
    reader = new BufferedReader(new InputStreamReader(connected.getInputStream, StandardCharsets.UTF_8))
    writer = new PrintWriter(connected.getOutputStream, true, StandardCharsets.UTF_8)
  }

  private def login(credentials: SmtpCredentials, extensions: List[String]): IO[Unit] =
    SmtpSession.mechanism(extensions) match {
      case Some("PLAIN") =>
        command(s"AUTH PLAIN ${SmtpSession.base64(s"\u0000${credentials.user}\u0000${credentials.password}")}", SmtpCode.Authenticated).void
      case Some(_) =>
        command("AUTH LOGIN", SmtpCode.Challenge) *>
          command(SmtpSession.base64(credentials.user), SmtpCode.Challenge) *>
          command(SmtpSession.base64(credentials.password), SmtpCode.Authenticated).void
      case None => IO.raiseError(new IllegalStateException(s"smtp offers no login this client speaks: ${extensions.mkString(", ")}"))
    }

  def to(address: String): IO[Unit] = command(s"RCPT TO:<$address>", SmtpCode.Ok).void

  def data(from: String, recipient: String, message: RenderedMessage): IO[Unit] =
    (command("DATA", SmtpCode.StartInput) *> IO.realTimeInstant).flatMap(sent => IO.blocking {
      SmtpSession.line(writer, s"Date: ${SmtpSession.date(sent)}")
      SmtpSession.line(writer, s"Message-ID: <${java.util.UUID.randomUUID()}@${config.client}>")
      SmtpSession.line(writer, s"From: <$from>")
      SmtpSession.line(writer, s"To: <$recipient>")
      SmtpSession.line(writer, s"Subject: ${SmtpSession.encoded(message.subject)}")
      SmtpSession.line(writer, "MIME-Version: 1.0")
      message.calendar match {
        case None =>
          SmtpSession.line(writer, "Content-Type: text/plain; charset=utf-8")
          SmtpSession.line(writer, SmtpSession.Quoted)
          SmtpSession.line(writer, "")
          SmtpSession.text(writer, message.body)
        case Some(calendar) =>
          val boundary = s"=_${java.util.UUID.randomUUID().toString}"
          SmtpSession.line(writer, s"""Content-Type: multipart/mixed; boundary="$boundary"""")
          SmtpSession.line(writer, "")
          SmtpSession.line(writer, s"--$boundary")
          SmtpSession.line(writer, "Content-Type: text/plain; charset=utf-8")
          SmtpSession.line(writer, SmtpSession.Quoted)
          SmtpSession.line(writer, "")
          SmtpSession.text(writer, message.body)
          SmtpSession.line(writer, "")
          SmtpSession.line(writer, s"--$boundary")
          SmtpSession.line(
            writer,
            s"""Content-Type: text/calendar; charset=utf-8; method=${SmtpSession.method(calendar)}; name="${config.attachment}"""",
          )
          SmtpSession.line(writer, s"""Content-Disposition: attachment; filename="${config.attachment}"""")
          SmtpSession.line(writer, SmtpSession.Quoted)
          SmtpSession.line(writer, "")
          SmtpSession.text(writer, calendar)
          SmtpSession.line(writer, "")
          SmtpSession.line(writer, s"--$boundary--")
      }
      SmtpSession.line(writer, ".")
      writer.flush()
      ()
    }) *> expect(SmtpCode.Ok).void

  def quit(): IO[Unit] =
    IO(writer != null).ifM(command("QUIT", SmtpCode.Closing).attempt.void, IO.unit) *> IO.blocking {
      socket.close()
      plain.close()
    }

  private def command(line: String, expected: Int): IO[SmtpReply] =
    IO.blocking(SmtpSession.line(writer, line)) *> expect(expected)

  private def expect(expected: Int): IO[SmtpReply] =
    IO.blocking(SmtpSession.reply(reader)).flatTap { reply =>
      IO.raiseError(new IllegalStateException(s"smtp answered $reply, expected $expected")).whenA(reply.code != expected)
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

  /** One reply, every continuation line read; a closed connection is a transport failure. */
  def reply(reader: BufferedReader): SmtpReply = {
    val lines = List.newBuilder[String]
    var code = -1
    var last = false
    while (!last) {
      val line = reader.readLine()
      if (line == null) throw new java.io.EOFException("smtp closed the connection")
      if (line.length < 3 || !line.take(3).forall(_.isDigit)) throw new java.io.IOException(s"smtp answered no code: $line")
      code = line.take(3).toInt
      last = line.length == 3 || line.charAt(3) != '-'
      lines += line.drop(4)
    }
    SmtpReply(code, lines.result())
  }

  /** The login mechanism to use of those the server offers, PLAIN before LOGIN. */
  def mechanism(extensions: List[String]): Option[String] = {
    val offered = extensions
      .map(_.toUpperCase)
      .filter(extension => extension.startsWith("AUTH ") || extension.startsWith("AUTH="))
      .flatMap(_.drop(5).split(' ').toList)
      .toSet
    List("PLAIN", "LOGIN").find(offered.contains)
  }

  def base64(raw: String): String = java.util.Base64.getEncoder.encodeToString(raw.getBytes(StandardCharsets.UTF_8))

  /** The moment a mail was sent, as its Date header carries it. */
  def date(sent: java.time.Instant): String =
    java.time.format.DateTimeFormatter.RFC_1123_DATE_TIME.format(sent.atZone(java.time.ZoneOffset.UTC))

  val Quoted = "Content-Transfer-Encoding: quoted-printable"

  /** A text written line by line, quoted, and doubled where a line begins with a dot. */
  def text(writer: PrintWriter, text: String): Unit =
    text.linesIterator.flatMap(quoted).foreach(line => SmtpSession.line(writer, escaped(line)))

  /** One line quoted-printable, broken softly so no encoded line exceeds 76 characters. */
  def quoted(line: String): List[String] = {
    val bytes = line.getBytes(StandardCharsets.UTF_8)
    val tokens = bytes.indices.map { index =>
      val octet = bytes(index) & 0xff
      val blank = octet == ' '.toInt || octet == '\t'.toInt
      if ((octet >= 33 && octet <= 126 && octet != '='.toInt) || (blank && index < bytes.length - 1)) octet.toChar.toString
      else f"=$octet%02X"
    }
    val lines = tokens.foldLeft(List("")) { (held, token) =>
      if (held.head.length + token.length <= 75) (held.head + token) :: held.tail
      else token :: s"${held.head}=" :: held.tail
    }
    lines.reverse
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

  /** A subject as encoded words of at most 75 characters, folded, split between characters. */
  def encoded(subject: String): String =
    if (subject.forall(character => character.toInt < 128 && !character.isControl)) subject
    else {
      val characters = subject.codePoints.toArray.toList.map(point => new String(Character.toChars(point)))
      val chunks = characters.foldLeft(List("")) { (held, character) =>
        if ((held.head + character).getBytes(StandardCharsets.UTF_8).length <= WordOctets) (held.head + character) :: held.tail
        else character :: held
      }
      chunks.reverse.map(chunk => s"=?utf-8?B?${base64(chunk)}?=").mkString("\r\n ")
    }

  /** The octets one encoded word carries: 45 encode to 60 characters, 72 with the markers. */
  private val WordOctets = 45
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