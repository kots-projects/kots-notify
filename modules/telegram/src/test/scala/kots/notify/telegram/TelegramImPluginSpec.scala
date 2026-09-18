package kots.notify.telegram

import cats.effect.IO
import kots.http.Address
import kots.http.testkit.{Answer, StubServer}
import kots.notify.{Channel, DeliveryOutcome, Recipient, RenderedMessage}
import munit.CatsEffectSuite

import java.time.Duration

/** A message sent to a Telegram chat by a bot, driven against a stub. */
class TelegramImPluginSpec extends CatsEffectSuite {

  private val stub = ResourceFunFixture(StubServer.resource)

  private val message = RenderedMessage("Booking cancelled", "Check-up with Dr A on 2026-10-02T09:00Z is cancelled.")

  private val recipient = Recipient.telegram("123456").fold(fail(_), identity)

  private def plugin(token: String, base: String, timeout: Duration = Duration.ofSeconds(10)) =
    new TelegramImPlugin(TelegramConfig(token, Address.of(base).fold(fail(_), identity), timeout))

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
      .map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("telegram answered 403")))
  }

  test("an api that is not there is a refusal, not a raise") {
    StubServer.resource
      .use(server => IO.pure(server.baseUri))
      .flatMap(gone => plugin("t", gone, Duration.ofMillis(500)).send(recipient, message))
      .map(outcome => assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString))
  }

  test("the payload names the chat and the text") {
    assertEquals(TelegramImPlugin.payload("123456", "one\ntwo"), """{"chat_id":"123456","text":"one\ntwo"}""")
  }
}
