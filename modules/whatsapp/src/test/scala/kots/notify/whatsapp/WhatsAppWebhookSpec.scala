package kots.notify.whatsapp

import cats.effect.IO
import kots.notify._
import kots.notify.mem.MemDeliveryLog
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets
import java.time.Instant

/** The webhook contract: signature, handshake and status updates. */
class WhatsAppWebhookSpec extends CatsEffectSuite {

  private val secret = "app-secret-1"

  private val delivered =
    """{"object":"whatsapp_business_account","entry":[{"id":"1","changes":[{"field":"messages","value":{"messaging_product":"whatsapp","statuses":[{"id":"wamid.A1","status":"delivered","timestamp":"1800000000","recipient_id":"34600000000"}]}}]}]}"""

  private val independent = "sha256=adfe82350cf499e98ae21a8aa4b102cd0027c9c98515ee1bfa82c08b789d4852"

  private def bytes(text: String) = text.getBytes(StandardCharsets.UTF_8)

  test("a signature made by an independent implementation is accepted") {
    assert(WhatsAppWebhook.authentic(secret, bytes(delivered), independent))
    assert(WhatsAppWebhook.authentic(secret, bytes(delivered), s" ${independent.toUpperCase.replace("SHA256", "sha256")} "))
  }

  test("a tampered body, another secret, an empty secret or a malformed header is refused") {
    assert(!WhatsAppWebhook.authentic(secret, bytes(delivered.replace("delivered", "failed")), independent))
    assert(!WhatsAppWebhook.authentic("other", bytes(delivered), independent))
    assert(!WhatsAppWebhook.authentic("", bytes(delivered), independent))
    assert(!WhatsAppWebhook.authentic(secret, bytes(delivered), independent.drop(7)))
    assert(!WhatsAppWebhook.authentic(secret, bytes(delivered), ""))
    assert(!WhatsAppWebhook.authentic(secret, bytes(delivered), independent.dropRight(1) + "0"))
  }

  test("the subscription handshake answers the challenge only for the configured token") {
    assertEquals(WhatsAppWebhook.handshake("tok", "subscribe", "tok", "12345"), Some("12345"))
    assertEquals(WhatsAppWebhook.handshake("tok", "subscribe", "bad", "12345"), None)
    assertEquals(WhatsAppWebhook.handshake("tok", "unsubscribe", "tok", "12345"), None)
    assertEquals(WhatsAppWebhook.handshake("", "subscribe", "", "12345"), None)
  }

  test("statuses map to states with the provider's time and an error code") {
    val body =
      """{"entry":[{"changes":[{"value":{"statuses":[
        |{"id":"wamid.S","status":"sent","timestamp":"1800000001"},
        |{"id":"wamid.D","status":"delivered","timestamp":"1800000002"},
        |{"id":"wamid.R","status":"read","timestamp":"1800000003"},
        |{"id":"wamid.F","status":"failed","timestamp":"1800000004","errors":[{"code":131026,"title":"Message undeliverable"}]},
        |{"id":"wamid.X","status":"deleted"},
        |{"id":"wamid.T","status":"sent","timestamp":"99999999999999"}]}},
        |{"field":"messages","value":{"messages":[{"from":"34600000000","text":{"body":"hi"}}]}}]}]}""".stripMargin
    val events = WhatsAppWebhook.events(body).fold(fail(_), identity)
    assertEquals(events.map(e => (e.provider.value, e.state)), List(
      ("wamid.S", DeliveryState.Sent), ("wamid.D", DeliveryState.Delivered), ("wamid.R", DeliveryState.Opened),
      ("wamid.F", DeliveryState.Bounced), ("wamid.T", DeliveryState.Sent)))
    assertEquals(events(3).reason, Some("whatsapp error 131026"))
    assertEquals(events.head.at, Some(Instant.ofEpochSecond(1800000001L)))
    assertEquals(events.last.at, None)
  }

  test("a body that is not json, or a status without id or status, is malformed") {
    assertEquals(WhatsAppWebhook.events("nope"), Left("body is not json"))
    assert(WhatsAppWebhook.events("""{"entry":[{"changes":[{"value":{"statuses":[{"status":"sent"}]}}]}]}""").isLeft)
    assert(WhatsAppWebhook.events("""{"entry":[{"changes":[{"value":{"statuses":[{"id":"a"}]}}]}]}""").isLeft)
    assert(WhatsAppWebhook.events("""{"entry":[{"changes":[{"value":{"statuses":[{"id":"a b","status":"sent"}]}}]}]}""").isLeft)
    assertEquals(WhatsAppWebhook.events("{}"), Right(Nil))
  }

  private val at = Instant.parse("2027-03-01T10:00:00Z")

  private def logged =
    MemDeliveryLog.create[IO].flatMap { log =>
      val record = DeliveryRecord(MessageId.parse("m1").toOption.get, WhatsAppChannel, "+34600000000", ProviderMessageId.parse("wamid.A1").toOption, DeliveryState.Sent, None, at, at)
      log.sent(record).as(log)
    }

  test("a signed callback moves the message to delivered; the same callback again changes nothing") {
    logged.flatMap { log =>
      for {
        first <- WhatsAppWebhook.record[IO](log, secret, bytes(delivered), independent, at.plusSeconds(60))
        second <- WhatsAppWebhook.record[IO](log, secret, bytes(delivered), independent, at.plusSeconds(120))
        read <- log.message(MessageId.parse("m1").toOption.get)
      } yield {
        assert(first.isInstanceOf[CallbackOutcome.Recorded] && !first.asInstanceOf[CallbackOutcome.Recorded].retry, first.toString)
        assertEquals(second.asInstanceOf[CallbackOutcome.Recorded].results.map(_.getClass.getSimpleName), List("Unchanged"))
        assertEquals(read.map(r => (r.state, r.updatedAt)), Some((DeliveryState.Delivered, Instant.ofEpochSecond(1800000000L))))
      }
    }
  }

  test("a forged callback is refused and the log is untouched") {
    logged.flatMap { log =>
      for {
        out <- WhatsAppWebhook.record[IO](log, secret, bytes(delivered), "sha256=00", at)
        read <- log.message(MessageId.parse("m1").toOption.get)
      } yield {
        assertEquals(out, CallbackOutcome.Forged)
        assertEquals(read.map(_.state), Some(DeliveryState.Sent))
      }
    }
  }

  test("a signed body that is not a status is malformed, and a status for an unknown message asks for a retry") {
    val unknown = delivered.replace("wamid.A1", "wamid.NOPE")
    val signed = (text: String) => "sha256=" + java.util.HexFormat.of().formatHex(Hmac.sha256(bytes(secret), bytes(text)))
    logged.flatMap { log =>
      for {
        bad <- WhatsAppWebhook.record[IO](log, secret, bytes("nope"), signed("nope"), at)
        late <- WhatsAppWebhook.record[IO](log, secret, bytes(unknown), signed(unknown), at)
      } yield {
        assertEquals(bad, CallbackOutcome.Malformed("body is not json"))
        assertEquals(late, CallbackOutcome.Recorded(List(Reported.Unmatched)))
        assert(late.asInstanceOf[CallbackOutcome.Recorded].retry)
      }
    }
  }
}
