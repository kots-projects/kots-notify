package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all._
import kots.http.Address
import kots.http.Client
import kots.http.Request

import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.time.Duration
import scala.concurrent.duration.DurationInt
import scala.concurrent.duration.FiniteDuration

/** What one delivered mail carried, as the server stored it. */
final case class ReceivedMail(raw: String) {

  private val parts = raw.split("\r\n\r\n", 2)

  /** The header block, continuation lines unfolded. */
  val headers: List[(String, String)] =
    parts(0)
      .replaceAll("\r\n[ \t]+", " ")
      .split("\r\n")
      .toList
      .flatMap { line =>
        line.split(":", 2) match {
          case Array(name, value) => List(name.trim.toLowerCase -> value.trim)
          case _                  => Nil
        }
      }

  val body: String = if (parts.length > 1) parts(1) else ""

  def header(name: String): Option[String] = headers.collectFirst { case (n, v) if n == name.toLowerCase => v }
}

/** A mail server in a container, on ports the host allocates, so no port is ever guessed. */
final class MailServer private (val host: String, val port: Int, api: Address, http: Client) {

  /** Every mail the server holds, oldest first. */
  def messages: IO[List[ReceivedMail]] = ids.flatMap(_.traverse(id => get("message", id, "raw").map(ReceivedMail(_))))

  /** Every mail the server holds, oldest first, as the server decoded it. */
  def decoded: IO[List[String]] = ids.flatMap(_.traverse(id => get("message", id)))

  def clear: IO[Unit] = http.send(Request.delete(api.path("api", "v1", "messages"), MailServer.Bound)).flatMap(_.successful.liftTo[IO]).void

  private def ids: IO[List[String]] =
    get("messages").map(MailServer.Id.findAllMatchIn(_).map(_.group(1)).toList.reverse)

  /** The body of a successful get of `path` under the api root. */
  private def get(path: String*): IO[String] =
    http.send(Request.get(api.path("api" +: "v1" +: path: _*), MailServer.Bound)).flatMap(_.successful.liftTo[IO]).map(_.body)
}

object MailServer {

  val Image = "axllent/mailpit:v1.33.1"

  private val Id = "\"ID\":\"([^\"]+)\"".r

  private val Bound = Duration.ofSeconds(5)

  private[smtp] val Smtp = 1025
  private[smtp] val Api = 8025

  /** A server with the given flags, the files of `mount` copied to `/etc/mail`. */
  def resource(flags: List[String], mount: Option[Path] = None): Resource[IO, MailServer] =
    (
      Resource.make(IO.blocking {
        val ports = List("-p", s"127.0.0.1::$Smtp", "-p", s"127.0.0.1::$Api")
        val id = output("docker" :: "create" :: "--log-driver" :: "json-file" :: ports ::: Image :: flags)
        mount.foreach(dir => output(List("docker", "cp", s"$dir/.", s"$id:/etc/mail")))
        output(List("docker", "start", id))
        id
      })(id => IO.blocking(run(List("docker", "rm", "-f", id))).void),
      Client.resource(Bound),
    ).tupled.evalMap { case (id, http) =>
      for {
        smtp <- bound(id, Smtp)
        api <- bound(id, Api).flatMap(at => IO.fromEither(Address.of(s"http://$at").leftMap(new IllegalStateException(_))))
        _ <- ready(http, api, 60.seconds)
      } yield new MailServer(smtp.takeWhile(_ != ':'), smtp.drop(smtp.lastIndexOf(':') + 1).toInt, api, http)
    }

  private def bound(id: String, port: Int): IO[String] =
    IO.blocking(output(List("docker", "port", id, s"$port/tcp")).linesIterator.next())

  private def ready(http: Client, api: Address, left: FiniteDuration): IO[Unit] =
    http.send(Request.get(api.path("readyz"), Bound)).map(_.status == 200).handleError(_ => false).flatMap {
      case true                     => IO.unit
      case false if left > 0.millis => IO.sleep(250.millis) *> ready(http, api, left - 250.millis)
      case false                    => IO.raiseError(new IllegalStateException(s"no answer at $api"))
    }

  private def output(command: List[String]): String =
    run(command) match {
      case (0, text) => text.trim
      case (_, text) => throw new IllegalStateException(text.trim)
    }

  private def run(command: List[String]): (Int, String) = {
    val process = new ProcessBuilder(command: _*).redirectErrorStream(true).start()
    val text = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    (process.waitFor(), text)
  }
}
