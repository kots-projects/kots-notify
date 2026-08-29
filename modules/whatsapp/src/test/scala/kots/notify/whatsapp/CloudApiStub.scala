package kots.notify.whatsapp

import cats.effect.{IO, Resource}
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import io.circe.{Json, parser}

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters._

/** A local server that answers as the WhatsApp Cloud API messages endpoint does, checking each request. */
final class CloudApiStub private (server: HttpServer, val token: String, val phoneNumberId: String, val version: String) {

  private val seen = new ConcurrentLinkedQueue[Json]()
  private val counter = new java.util.concurrent.atomic.AtomicInteger(0)

  private[whatsapp] def close(): Unit = server.stop(0)

  def baseUri: String = s"http://127.0.0.1:${server.getAddress.getPort}"

  def received: List[Json] = seen.asScala.toList

  private def reply(exchange: HttpExchange, status: Int, body: Json): Unit = {
    val bytes = body.noSpaces.getBytes(StandardCharsets.UTF_8)
    exchange.getResponseHeaders.add("Content-Type", "application/json")
    exchange.sendResponseHeaders(status, bytes.length.toLong)
    exchange.getResponseBody.write(bytes)
    exchange.close()
  }

  private def failure(exchange: HttpExchange, status: Int, code: Int, kind: String, message: String): Unit =
    reply(exchange, status, Json.obj("error" -> Json.obj(
      "message" -> Json.fromString(message), "type" -> Json.fromString(kind), "code" -> Json.fromInt(code), "fbtrace_id" -> Json.fromString("trace"))))

  private[whatsapp] def handle(exchange: HttpExchange): Unit = {
    val body = new String(exchange.getRequestBody.readAllBytes(), StandardCharsets.UTF_8)
    val path = exchange.getRequestURI.getPath
    val auth = Option(exchange.getRequestHeaders.getFirst("Authorization"))
    val json = parser.parse(body).toOption
    val cursor = json.map(_.hcursor)
    def text(path: String*) = cursor.flatMap(c => path.foldLeft[io.circe.ACursor](c)(_.downField(_)).as[String].toOption)
    val params = cursor.flatMap(_.downField("template").downField("components").downArray.downField("parameters").as[List[Json]].toOption).getOrElse(Nil)
    if (exchange.getRequestMethod != "POST" || path != s"/$version/$phoneNumberId/messages")
      failure(exchange, 404, 100, "GraphMethodException", "Unsupported post request")
    else if (!auth.contains(s"Bearer $token"))
      failure(exchange, 401, 190, "OAuthException", "Invalid OAuth access token")
    else if (!Option(exchange.getRequestHeaders.getFirst("Content-Type")).exists(_.startsWith("application/json")))
      failure(exchange, 400, 100, "OAuthException", "Content-Type must be application/json")
    else if (json.isEmpty || text("messaging_product").contains("whatsapp") == false || text("type").contains("template") == false)
      failure(exchange, 400, 100, "OAuthException", "Param messaging_product is required")
    else if (!text("to").exists(_.matches("\\+?[1-9][0-9]{6,14}")))
      failure(exchange, 400, 131030, "OAuthException", "Recipient phone number not in allowed list")
    else if (text("template", "name").isEmpty || text("template", "language", "code").isEmpty)
      failure(exchange, 400, 132000, "OAuthException", "Number of parameters does not match the expected number of params")
    else if (params.exists(p => !p.hcursor.get[String]("type").contains("text") || p.hcursor.get[String]("text").isLeft))
      failure(exchange, 400, 132012, "OAuthException", "Parameter format does not match format in the created template")
    else {
      seen.add(json.get)
      val number = text("to").get.stripPrefix("+")
      reply(exchange, 200, Json.obj(
        "messaging_product" -> Json.fromString("whatsapp"),
        "contacts" -> Json.arr(Json.obj("input" -> Json.fromString(number), "wa_id" -> Json.fromString(number))),
        "messages" -> Json.arr(Json.obj("id" -> Json.fromString(s"wamid.STUB${counter.incrementAndGet()}")))))
    }
  }
}

object CloudApiStub {

  def resource(token: String = "EAAtoken", phoneNumberId: String = "1055", version: String = "v21.0"): Resource[IO, CloudApiStub] =
    Resource.make(IO {
      val http = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
      val stub = new CloudApiStub(http, token, phoneNumberId, version)
      http.createContext("/", exchange => stub.handle(exchange))
      http.start()
      stub
    })(stub => IO(stub.close()))
}
