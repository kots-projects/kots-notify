package kots.notify

import com.sun.net.httpserver.HttpExchange
import com.sun.net.httpserver.HttpServer

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentLinkedQueue

/** One request the test server received. */
final case class ReceivedRequest(
    method: String,
    path: String,
    authorization: String,
    contentType: String,
    body: String,
    headers: Map[String, String],
) {

  /** One header the request carried, by the name it carried it under. */
  def header(name: String): String = headers.getOrElse(name.toLowerCase, "")
}

/** An HTTP server on a port the kernel allocates, answering with a status the test names. */
final class TestHttpServer(status: Int = 200, answer: String = "", statuses: List[Int] = Nil) {

  private val server = HttpServer.create(new InetSocketAddress("0.0.0.0", 0), 0)
  private val received = new ConcurrentLinkedQueue[ReceivedRequest]()
  private val turns = new java.util.concurrent.atomic.AtomicInteger(0)

  server.createContext(
    "/",
    (exchange: HttpExchange) => {
      val sent = new String(exchange.getRequestBody.readAllBytes(), StandardCharsets.UTF_8)
      received.add(
        ReceivedRequest(
          exchange.getRequestMethod,
          exchange.getRequestURI.toString,
          Option(exchange.getRequestHeaders.getFirst("Authorization")).getOrElse(""),
          Option(exchange.getRequestHeaders.getFirst("Content-Type")).getOrElse(""),
          sent,
          {
            val collected = Map.newBuilder[String, String]
            exchange.getRequestHeaders.forEach(
              (name, values) => collected += (name.toLowerCase -> Option(values).filter(!_.isEmpty).map(_.get(0)).getOrElse("")),
            )
            collected.result()
          },
        ),
      )
      val answered = if (statuses.isEmpty) status else statuses(turns.getAndIncrement() min (statuses.size - 1))
      val payload = answer.getBytes(StandardCharsets.UTF_8)
      exchange.getResponseHeaders.add("Content-Type", "application/json")
      exchange.sendResponseHeaders(answered, payload.length.toLong)
      exchange.getResponseBody.write(payload)
      exchange.close()
    },
  )
  server.setExecutor(null)

  def start(): TestHttpServer = {
    server.start()
    this
  }

  def baseUri: String = s"http://127.0.0.1:${server.getAddress.getPort}"

  def requests: List[ReceivedRequest] = {
    val builder = List.newBuilder[ReceivedRequest]
    val iterator = received.iterator()
    while (iterator.hasNext) builder += iterator.next()
    builder.result()
  }

  def stop(): Unit = server.stop(0)
}