package kots.notify.smtp

import java.net.URI
import java.net.http.HttpClient
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.time.Duration
import java.time.Instant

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
final class MailServer private (container: String, val host: String, val port: Int, api: URI) {

  private val http = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(5)).build()

  /** Every mail the server holds, oldest first. */
  def messages: List[ReceivedMail] = ids.map(id => ReceivedMail(get(s"/api/v1/message/$id/raw")))

  /** Every mail the server holds, oldest first, as the server decoded it. */
  def decoded: List[String] = ids.map(id => get(s"/api/v1/message/$id"))

  private def ids: List[String] = MailServer.Id.findAllMatchIn(get("/api/v1/messages")).map(_.group(1)).toList.reverse

  def clear(): Unit = {
    http.send(HttpRequest.newBuilder(api.resolve("/api/v1/messages")).DELETE().build(), HttpResponse.BodyHandlers.discarding())
    ()
  }

  def stop(): Unit = {
    MailServer.docker("rm", "-f", container)
    ()
  }

  private[smtp] def ready: Boolean =
    try http.send(HttpRequest.newBuilder(api.resolve("/readyz")).build(), HttpResponse.BodyHandlers.discarding()).statusCode == 200
    catch { case _: java.io.IOException => false }

  private def get(path: String): String =
    http.send(HttpRequest.newBuilder(api.resolve(path)).build(), HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8)).body
}

object MailServer {

  val Image = "axllent/mailpit:v1.33.1"

  private val Id = "\"ID\":\"([^\"]+)\"".r

  private val Smtp = 1025
  private val Api = 8025

  /** Starts a server with the given flags, `mount` shown to it read-only at `/etc/mail`. */
  def start(flags: List[String], mount: Option[Path] = None): MailServer = {
    val volume = mount.toList.flatMap(dir => List("-v", s"$dir:/etc/mail:ro"))
    val run = List("run", "-d", "--rm", "-p", s"127.0.0.1::$Smtp", "-p", s"127.0.0.1::$Api") ++ volume ++ (Image :: flags)
    val container = docker(run: _*).trim
    val server = new MailServer(container, "127.0.0.1", published(container, Smtp), URI.create(s"http://127.0.0.1:${published(container, Api)}"))
    val deadline = Instant.now.plusSeconds(30)
    while (!server.ready && Instant.now.isBefore(deadline)) Thread.sleep(100)
    if (!server.ready) {
      server.stop()
      sys.error(s"mail server $container never became ready")
    }
    server
  }

  private def published(container: String, port: Int): Int =
    docker("port", container, s"$port/tcp").linesIterator.next().trim.split(":").last.toInt

  private def docker(arguments: String*): String = {
    val process = new ProcessBuilder(("docker" +: arguments): _*).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    if (process.waitFor() != 0) sys.error(s"docker ${arguments.mkString(" ")} failed: $output")
    output
  }
}
