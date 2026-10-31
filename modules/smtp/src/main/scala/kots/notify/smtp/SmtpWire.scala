package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all._
import kots.notify.RefusalKind

import java.io.BufferedReader
import java.io.InputStreamReader
import java.io.PrintWriter
import java.net.InetSocketAddress
import java.net.Socket
import java.nio.charset.StandardCharsets
import javax.net.ssl.SSLContext
import javax.net.ssl.SSLSocket

/** One open connection: lines written in crlf, replies read whole. */
private[smtp] final class SmtpWire private (socket: Socket, reader: BufferedReader, writer: PrintWriter) {

  def write(lines: List[String]): IO[Unit] =
    IO.blocking {
      writer.print(lines.map(_ + SmtpWire.End).mkString)
      writer.flush()
    }

  def expect(expected: Int, refusal: RefusalKind): IO[SmtpReply] =
    SmtpReply.read(IO.blocking(Option(reader.readLine()))).flatTap { reply =>
      IO.raiseError(SmtpFailure.Rejected(reply, expected, SmtpCode.kind(reply.code, refusal))).whenA(reply.code != expected)
    }

  def step(step: SmtpStep): IO[SmtpReply] = write(List(step.command)) *> expect(step.expected, step.refusal)

  /** This connection encrypted in place, the server's certificate checked against `host`. */
  def upgrade(host: String, port: Int, context: SSLContext): Resource[IO, SmtpWire] =
    SmtpWire.over(Resource.fromAutoCloseable(IO.blocking[Socket] {
      val tls = context.getSocketFactory.createSocket(socket, host, port, true).asInstanceOf[SSLSocket]
      val parameters = tls.getSSLParameters
      parameters.setEndpointIdentificationAlgorithm("HTTPS")
      tls.setSSLParameters(parameters)
      tls.startHandshake()
      tls
    }))
}

private[smtp] object SmtpWire {

  /** A server reads a bare lf as part of the line it is still waiting for. */
  val End = "\r\n"

  def connect(config: SmtpConfig): Resource[IO, SmtpWire] =
    over(Resource.fromAutoCloseable(IO(new Socket)).evalTap { socket =>
      IO.blocking {
        socket.connect(new InetSocketAddress(config.host, config.port), config.timeout.toMillis.toInt)
        socket.setSoTimeout(config.timeout.toMillis.toInt)
      }
    })

  private def over(socket: Resource[IO, Socket]): Resource[IO, SmtpWire] =
    socket.evalMap { open =>
      IO.blocking(
        new SmtpWire(
          open,
          new BufferedReader(new InputStreamReader(open.getInputStream, StandardCharsets.UTF_8)),
          new PrintWriter(open.getOutputStream, false, StandardCharsets.UTF_8),
        ),
      )
    }
}
