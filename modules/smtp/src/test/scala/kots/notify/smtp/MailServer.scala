package kots.notify.smtp

import java.net.URI
import java.net.http.HttpClient
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.nio.charset.StandardCharsets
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
final class MailServer private (container: MailContainer) {

  private val http = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(5)).build()

  private val api = URI.create(s"http://${container.getHost}:${container.getMappedPort(MailServer.Api)}")

  val host: String = container.getHost

  val port: Int = container.getMappedPort(MailServer.Smtp)

  /** Every mail the server holds, oldest first. */
  def messages: List[ReceivedMail] = ids.map(id => ReceivedMail(get(s"/api/v1/message/$id/raw")))

  /** Every mail the server holds, oldest first, as the server decoded it. */
  def decoded: List[String] = ids.map(id => get(s"/api/v1/message/$id"))

  private def ids: List[String] = MailServer.Id.findAllMatchIn(get("/api/v1/messages")).map(_.group(1)).toList.reverse

  def clear(): Unit = {
    http.send(HttpRequest.newBuilder(api.resolve("/api/v1/messages")).DELETE().build(), HttpResponse.BodyHandlers.discarding())
    ()
  }

  def stop(): Unit = container.stop()

  private def get(path: String): String =
    http.send(HttpRequest.newBuilder(api.resolve(path)).build(), HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8)).body
}

object MailServer {

  val Image = "axllent/mailpit:v1.33.1"

  private val Id = "\"ID\":\"([^\"]+)\"".r

  private[smtp] val Smtp = 1025
  private[smtp] val Api = 8025

  /** Starts a server with the given flags, the files of `mount` copied to `/etc/mail`. */
  def start(flags: List[String], mount: Option[Path] = None): MailServer = {
    val container = new MailContainer(flags)
    mount.foreach(dir => container.withCopyFileToContainer(MountableFile.forHostPath(dir), "/etc/mail"))
    container.start()
    new MailServer(container)
  }
}
