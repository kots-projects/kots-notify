package kots.notify.smtp

import java.io.PrintWriter
import java.net.InetAddress
import java.net.ServerSocket
import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicBoolean

/** What one SMTP conversation carried. */
final case class ReceivedMail(from: String, recipients: List[String], subject: String, body: String)

/** An SMTP server on a port the kernel allocates, so no port is ever guessed.
  *
  * It reads the conversation as bytes and ends a message on the crlf terminator, which is what a real
  * server does: a client that sends a bare lf has not ended its line, so its message never ends and
  * this one waits, exactly as a mail server does. A fake that accepts what a real server refuses is a
  * fake that hides the defect it was written to find.
  */
final class TestSmtp(refuseRecipients: Boolean = false) {

  private val server = new ServerSocket(0, 16, InetAddress.getLoopbackAddress)
  private val received = new ConcurrentLinkedQueue[ReceivedMail]()
  private val running = new AtomicBoolean(true)
  private val thread = new Thread(new Runnable { def run(): Unit = serve() }, "test-smtp")
  thread.setDaemon(true)

  def start(): TestSmtp = {
    thread.start()
    this
  }

  def port: Int = server.getLocalPort

  def messages: List[ReceivedMail] = {
    val builder = List.newBuilder[ReceivedMail]
    val iterator = received.iterator()
    while (iterator.hasNext) builder += iterator.next()
    builder.result()
  }

  def stop(): Unit = {
    running.set(false)
    try server.close()
    catch { case _: java.io.IOException => () }
    thread.join(2000L)
  }

  private def serve(): Unit =
    while (running.get()) {
      try {
        val socket = server.accept()
        socket.setSoTimeout(10000)
        converse(socket)
        socket.close()
      } catch {
        case failure: Exception => System.err.println(s"the fake smtp conversation failed: ${failure.getMessage}")
      }
    }

  private def converse(socket: java.net.Socket): Unit = {
    val carried = new Conversation(socket)
    val writer = new PrintWriter(socket.getOutputStream, true, StandardCharsets.UTF_8)
    writer.print("220 test-smtp ready\r\n")
    writer.flush()
    var from = ""
    val recipients = List.newBuilder[String]
    var line = carried.line()
    while (line != null) {
      val upper = line.toUpperCase
      if (upper.startsWith("EHLO") || upper.startsWith("HELO")) writer.print("250 test-smtp\r\n")
      else if (upper.startsWith("MAIL FROM:")) {
        from = line.drop("MAIL FROM:".length).trim.stripPrefix("<").stripSuffix(">")
        writer.print("250 sender ok\r\n")
      } else if (upper.startsWith("RCPT TO:")) {
        val address = line.drop("RCPT TO:".length).trim.stripPrefix("<").stripSuffix(">")
        if (refuseRecipients) writer.print("550 no such recipient\r\n")
        else {
          recipients += address
          writer.print("250 recipient ok\r\n")
        }
      } else if (upper.startsWith("DATA")) {
        writer.print("354 end with .\r\n")
        writer.flush()
        val read = readMessage(carried)
        read.foreach { case (subject, body) =>
          received.add(ReceivedMail(from, recipients.result(), subject, body))
          writer.print("250 queued\r\n")
        }
        line = null
      } else if (upper.startsWith("QUIT")) {
        writer.print("221 bye\r\n")
        writer.flush()
        line = null
      } else writer.print("250 ok\r\n")
      writer.flush()
      if (line != null) line = carried.line()
    }
  }

  /** Reads the message until the crlf dot crlf a server waits for, and refuses anything else. */
  private def readMessage(carried: Conversation): Option[(String, String)] = {
    val text = carried.untilTerminator()
    require(
      TestSmtp.endsEveryLineInCrlf(text),
      s"the conversation did not end every line in crlf, which a server waits for: ${text.takeRight(160).replace("\r", "<cr>").replace("\n", "<lf>")}",
    )
    val lines = text.split("\r\n", -1).toList
    val headers = lines.takeWhile(_.nonEmpty)
    val body = lines.dropWhile(_.nonEmpty).drop(1)
    Some((headers.find(_.toLowerCase.startsWith("subject:")).map(_.drop("subject:".length).trim).getOrElse(""), body.mkString("\n")))
  }

  /** The bytes of one conversation, read as a server reads them.
    *
    * The socket is wrapped in a buffered stream once, so the command lines and the message that
    * follows are read through the same buffer: a server that read the commands unbuffered and the
    * message from the raw socket would lose whatever the first read buffered away.
    */
  private final class Conversation(socket: java.net.Socket) {

    private val stream = new java.io.BufferedInputStream(socket.getInputStream)

    /** One command line, without its terminator, or null at the end of the conversation. */
    def line(): String = {
      val builder = new StringBuilder
      var ended = false
      while (!ended) {
        val next = stream.read()
        if (next < 0) ended = true
        else if (next == '\n'.toInt) ended = true
        else if (next != '\r'.toInt) builder.append(next.toChar)
      }
      if (builder.isEmpty && ended) null else builder.toString
    }

    /** The message, which ends at the crlf dot crlf and nowhere else. */
    def untilTerminator(): String = {
      val builder = new java.io.ByteArrayOutputStream()
      var done = false
      while (!done) {
        val next = stream.read()
        if (next < 0) done = true
        else {
          builder.write(next)
          if (builder.size() >= 5 && TestSmtp.endsMessage(builder.toByteArray)) done = true
        }
      }
      val held = builder.toString(StandardCharsets.UTF_8)
      require(
        TestSmtp.endsMessage(builder.toByteArray),
        s"the conversation never ended with the crlf dot crlf a server waits for: ${held.takeRight(160).replace("\r", "<cr>").replace("\n", "<lf>")}",
      )
      held.dropRight(5)
    }
  }
}

object TestSmtp {

  /** Whether every line of what was carried ends in crlf, which is what a server reads. */
  def endsEveryLineInCrlf(text: String): Boolean =
    text.isEmpty || text.split("\r\n", -1).length - 1 == text.count(_ == 0x0a)

  /** Whether what has been carried so far ends at the crlf dot crlf that ends a message. */
  def endsMessage(carried: Array[Byte]): Boolean =
    carried.length >= 5 &&
      carried(carried.length - 5) == 0x0d && carried(carried.length - 4) == 0x0a &&
      carried(carried.length - 3) == 0x2e && carried(carried.length - 2) == 0x0d && carried(carried.length - 1) == 0x0a
}