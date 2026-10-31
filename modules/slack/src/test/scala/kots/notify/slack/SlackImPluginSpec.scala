package kots.notify.slack

import cats.effect.IO
import kots.http.{Address, Client, FakeClient}
import kots.http.testkit.{Answer, StubServer}
import kots.notify.{Channel, DeliveryOutcome, Recipient, RefusalKind, RenderedMessage}
import munit.CatsEffectSuite

import java.time.Duration

/** A message posted to a Slack channel through the web API, driven against a stub. */
class SlackImPluginSpec extends CatsEffectSuite {

  private val stub = ResourceFunFixture(StubServer.resource)

  private val client = ResourceSuiteLocalFixture("client", Client.resource(Duration.ofSeconds(10)))

  override def munitFixtures = List(client)

  private val message = RenderedMessage("Booking cancelled", "Check-up \"annual\" with Dr A on 2026-10-02T09:00Z is cancelled.")

  private val recipient = Recipient.slack("#bookings").fold(fail(_), identity)

  private def plugin(token: String, base: String, timeout: Duration = Duration.ofSeconds(10)) =
    new SlackImPlugin(SlackConfig(token, Address.of(base).fold(fail(_), identity), timeout), client())

  stub.test("slack posts the message to chat.postMessage with a bearer token") { server =>
    (server.next(Answer.of(200, """{"ok":true}""")) *> plugin("xoxb-1", server.baseUri).send(recipient, message)).product(server.take).map {
      case (outcome, query) =>
        assertEquals(outcome, DeliveryOutcome.Delivered)
        assertEquals((query.method, query.path), ("POST", "/api/chat.postMessage"))
        assertEquals(query.header("Authorization"), Some("Bearer xoxb-1"))
        assertEquals(query.header("Content-Type"), Some("application/json"))
        assert(query.body.contains("\"channel\":\"#bookings\""), query.body)
        assert(query.body.contains("cancelled"), query.body)
        assert(!query.body.contains("\n"), query.body)
    }
  }

  stub.test("a quotation mark inside the text is escaped, so the payload stays json") { server =>
    (server.next(Answer.of(200, """{"ok":true}""")) *> plugin("t", server.baseUri).send(recipient, message) *> server.take)
      .map(query => assert(query.body.contains("\\\""), query.body))
  }

  test("the plugin serves the slack channel") {
    assertEquals(plugin("t", "http://127.0.0.1:1", Duration.ofSeconds(1)).channel, Channel.Slack)
  }

  stub.test("an api that answers with an error status is a refusal, not a delivery") { server =>
    (server.next(Answer.of(403, "")) *> plugin("t", server.baseUri).send(recipient, message))
      .map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("slack answered 403", RefusalKind.Remote)))
  }

  stub.test("a 200 answer with ok false is a refusal naming the error") { server =>
    (server.next(Answer.of(200, """{"ok":false,"error":"channel_not_found"}""")) *> plugin("t", server.baseUri).send(recipient, message))
      .map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("slack refused: channel_not_found", RefusalKind.Remote)))
  }

  stub.test("a 200 answer that is not json is a refusal") { server =>
    (server.next(Answer.of(200, "<html>")) *> plugin("t", server.baseUri).send(recipient, message))
      .map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("slack answered a body that is not json", RefusalKind.Remote)))
  }

  test("an api that is not there is a refusal, not a raise") {
    StubServer.resource
      .use(server => IO.pure(server.baseUri))
      .flatMap(gone => plugin("t", gone, Duration.ofMillis(500)).send(recipient, message))
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("the payload names the channel, the text and the unfurled links flag") {
    assertEquals(SlackImPlugin.payload("#bookings", "one\ntwo").noSpaces, """{"channel":"#bookings","text":"one\ntwo","unfurl_links":false}""")
  }

  stub.test("any text and channel survive the payload as the json they were") { server =>
    val awkward = "a \"quote\", a \\ slash, a \u0001 bell and a\nbreak"
    val odd = Recipient.slack("#o\u0007dd").fold(fail(_), identity)
    (server.next(Answer.of(200, """{"ok":true}""")) *> plugin("t", server.baseUri).send(odd, RenderedMessage("s", awkward)) *> server.take).map { query =>
      val read = io.circe.parser.parse(query.body).fold(failure => fail(failure.message), _.hcursor)
      assertEquals(read.get[String]("text"), Right(awkward))
      assertEquals(read.get[String]("channel"), Right(odd.address))
    }
  }

  test("a client that raises with no answer is unreachable, not a raise") {
    val broken = new Client { def send(request: kots.http.Request): IO[kots.http.Reply] = IO.raiseError(new IllegalStateException("no answer")) }
    new SlackImPlugin(SlackConfig("t", Address.of("http://127.0.0.1:1").fold(fail(_), identity), Duration.ofSeconds(1)), broken).send(recipient, message)
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("every message is sent through the client the plugin is given") {
    for {
      fake <- FakeClient.create
      shared = new SlackImPlugin(SlackConfig("t", Address.of("http://127.0.0.1:1").fold(fail(_), identity), Duration.ofSeconds(1)), fake)
      _ <- fake.next(kots.http.Reply.of(200, """{"ok":true}"""))
      _ <- fake.next(kots.http.Reply.of(200, """{"ok":true}"""))
      outcomes <- shared.send(recipient, message).product(shared.send(recipient, message))
      sent <- fake.requests
    } yield {
      assertEquals(outcomes, (DeliveryOutcome.Delivered, DeliveryOutcome.Delivered))
      assertEquals(sent.map(_.address.uri.getPath), List("/api/chat.postMessage", "/api/chat.postMessage"))
    }
  }

  test("a config shown as text carries no token") {
    val shown = SlackConfig("xoxb-secret-77", Address.of("http://127.0.0.1:1").fold(fail(_), identity), Duration.ofSeconds(1)).toString
    assert(!shown.contains("xoxb-secret-77"), shown)
  }
}
