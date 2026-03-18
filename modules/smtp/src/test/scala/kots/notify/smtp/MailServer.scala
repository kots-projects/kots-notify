package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all._
import kots.http.Client
import kots.http.Request

import java.nio.file.Path
import java.time.Duration
import org.testcontainers.containers.GenericContainer
import org.testcontainers.containers.wait.strategy.Wait
import org.testcontainers.utility.DockerImageName
import org.testcontainers.utility.MountableFile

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

/** The mail server image, its SMTP and API ports exposed. */
private final class MailContainer(flags: List[String])
    extends GenericContainer[MailContainer](DockerImageName.parse(MailServer.Image)) {
  withExposedPorts(MailServer.Smtp, MailServer.Api)
  withCommand(flags: _*)
  waitingFor(Wait.forHttp("/readyz").forPort(MailServer.Api).forStatusCode(200))
}

/** A mail server in a container, on ports the host allocates, so no port is ever guessed. */
final class MailServer private (val host: String, val port: Int, api: String, http: Client) {

  /** Every mail the server holds, oldest first. */
  def messages: IO[List[ReceivedMail]] = ids.flatMap(_.traverse(id => get(s"/api/v1/message/$id/raw").map(ReceivedMail(_))))

  /** Every mail the server holds, oldest first, as the server decoded it. */
  def decoded: IO[List[String]] = ids.flatMap(_.traverse(id => get(s"/api/v1/message/$id")))

  def clear: IO[Unit] = http.send(Request.delete(s"$api/api/v1/messages", MailServer.Bound)).void

  private def ids: IO[List[String]] =
    get("/api/v1/messages").map(MailServer.Id.findAllMatchIn(_).map(_.group(1)).toList.reverse)

  private def get(path: String): IO[String] = http.send(Request.get(s"$api$path", MailServer.Bound)).map(_.body)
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
        val container = new MailContainer(flags)
        mount.foreach(dir => container.withCopyFileToContainer(MountableFile.forHostPath(dir), "/etc/mail"))
        container.start()
        container
      })(container => IO.blocking(container.stop())),
      Client.resource(Bound),
    ).mapN { (container, http) =>
      val host = container.getHost
      new MailServer(host, container.getMappedPort(Smtp), s"http://$host:${container.getMappedPort(Api)}", http)
    }
}
