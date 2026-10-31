package kots.notify.telegram

import cats.effect.IO
import kots.http.{Address, Client, FakeClient}
import kots.http.testkit.{Answer, StubServer}
import kots.notify.{Channel, DeliveryOutcome, Recipient, RefusalKind, RenderedMessage}
import munit.CatsEffectSuite

import java.time.Duration

/** A message sent to a Telegram chat by a bot, driven against a stub. */
class TelegramImPluginSpec extends CatsEffectSuite {

  private val stub = ResourceFunFixture(StubServer.resource)

  private val client = ResourceSuiteLocalFixture("client", Client.resource(Duration.ofSeconds(10)))

  override def munitFixtures = List(client)

  private val message = RenderedMessage("Booking cancelled", "Check-up with Dr A on 2026-10-02T09:00Z is cancelled.")

  private val recipient = Recipient.telegram("123456").fold(fail(_), identity)

  private def plugin(token: String, base: String, timeout: Duration = Duration.ofSeconds(10)) =
    new TelegramImPlugin(TelegramConfig(token, Address.of(base).fold(fail(_), identity), timeout), client())

  stub.test("telegram posts the message to the bot's sendMessage endpoint, the token's colon kept") { server =>
    (server.next(Answer.of(200, """{"ok":true}""")) *> plugin("123:bot-1", server.baseUri).send(recipient, message)).product(server.take).map {
      case (outcome, query) =>
        assertEquals(outcome, DeliveryOutcome.Delivered)
        assertEquals((query.method, query.path), ("POST", "/bot123:bot-1/sendMessage"))
        assertEquals(query.header("Content-Type"), Some("application/json"))
        assertEquals(query.header("Authorization"), None)
        assert(query.body.contains("\"chat_id\":\"123456\""), query.body)
        assert(query.body.contains("cancelled"), query.body)
    }
  }

  test("the plugin serves the telegram channel") {
    assertEquals(plugin("t", "http://127.0.0.1:1", Duration.ofSeconds(1)).channel, Channel.Telegram)
  }

  stub.test("an api that answers with an error status is a refusal, not a delivery") { server =>
    (server.next(Answer.of(403, "")) *> plugin("t", server.baseUri).send(recipient, message))
      .map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("telegram answered 403", RefusalKind.Remote)))
  }

  test("an api that is not there is a refusal, not a raise") {
    StubServer.resource
      .use(server => IO.pure(server.baseUri))
      .flatMap(gone => plugin("t", gone, Duration.ofMillis(500)).send(recipient, message))
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("the payload names the chat and the text") {
    assertEquals(TelegramImPlugin.payload("123456", "one\ntwo").noSpaces, """{"chat_id":"123456","text":"one\ntwo"}""")
  }

  stub.test("any text survives the payload as the json it was") { server =>
    val awkward = "a \"quote\", a \\ slash, a \u0001 bell and a\nbreak"
    (server.next(Answer.of(200, """{"ok":true}""")) *> plugin("t", server.baseUri).send(recipient, RenderedMessage("s", awkward)) *> server.take).map { query =>
      val read = io.circe.parser.parse(query.body).fold(failure => fail(failure.message), _.hcursor)
      assertEquals(read.get[String]("text"), Right(awkward))
      assertEquals(read.get[String]("chat_id"), Right("123456"))
    }
  }

  test("a client that raises with no answer is unreachable, not a raise") {
    val broken = new Client { def send(request: kots.http.Request): IO[kots.http.Reply] = IO.raiseError(new IllegalStateException("no answer")) }
    new TelegramImPlugin(TelegramConfig("t", Address.of("http://127.0.0.1:1").fold(fail(_), identity), Duration.ofSeconds(1)), broken).send(recipient, message)
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("every message is sent through the client the plugin is given") {
    for {
      fake <- FakeClient.create
      shared = new TelegramImPlugin(TelegramConfig("t", Address.of("http://127.0.0.1:1").fold(fail(_), identity), Duration.ofSeconds(1)), fake)
      _ <- fake.next(kots.http.Reply.of(200, """{"ok":true}"""))
      _ <- fake.next(kots.http.Reply.of(200, """{"ok":true}"""))
      outcomes <- shared.send(recipient, message).product(shared.send(recipient, message))
      sent <- fake.requests
    } yield {
      assertEquals(outcomes, (DeliveryOutcome.Delivered, DeliveryOutcome.Delivered))
      assertEquals(sent.map(_.address.uri.getPath), List("/bott/sendMessage", "/bott/sendMessage"))
    }
  }

  test("a config shown as text carries no bot token") {
    val shown = TelegramConfig("bot-secret-77", Address.of("http://127.0.0.1:1").fold(fail(_), identity), Duration.ofSeconds(1)).toString
    assert(!shown.contains("bot-secret-77"), shown)
  }

  test("a refusal for an unreachable api carries no bot token") {
    plugin("bot-secret-77", "http://127.0.0.1:1", Duration.ofMillis(500)).send(recipient, message).map {
      case DeliveryOutcome.Refused(reason, _) => assert(!reason.contains("bot-secret-77"), reason)
      case other                           => fail(other.toString)
    }
  }
}
