package kots.notify

import munit.FunSuite

import java.time.Instant

class DeliveryStateSpec extends FunSuite {

  test("a state is read back by its name") {
    DeliveryState.all.foreach(state => assertEquals(DeliveryState.parse(state.name), Right(state)))
    assertEquals(DeliveryState.parse("lost"), Left("not a delivery state: lost"))
    assertEquals(DeliveryState.Opened.toString, "opened")
  }

  test("ids are bounded text without spaces or control characters") {
    assert(MessageId.parse("m-1").isRight)
    assert(ProviderMessageId.parse("wamid.HBgL=").isRight)
    List("", "a b", "a\nb", "x" * 257).foreach { raw =>
      assert(MessageId.parse(raw).isLeft, raw)
      assert(ProviderMessageId.parse(raw).isLeft, raw)
    }
    assertEquals(MessageId.parse("m-1").map(_.toString), Right("m-1"))
    assertEquals(ProviderMessageId.parse("p-1").map(_.toString), Right("p-1"))
  }

  private val at = Instant.parse("2027-03-01T10:00:00Z")
  private val record = DeliveryRecord(
    MessageId.parse("m").fold(sys.error, identity), Channel.Sms, "+1", ProviderMessageId.parse("p").toOption, DeliveryState.Sent, None, at, at,
  )
  private def event(state: DeliveryState, when: Option[Instant] = None) =
    DeliveryEvent(ProviderMessageId.parse("p").fold(sys.error, identity), state, when, Some("why"))

  test("an event ranking higher advances the record, at the provider's time when it gives one") {
    val later = at.plusSeconds(60)
    assertEquals(DeliveryLog.advance(record, event(DeliveryState.Delivered, Some(later)), later.plusSeconds(5)).map(r => (r.state, r.updatedAt, r.reason)),
      Some((DeliveryState.Delivered, later, Some("why"))))
    assertEquals(DeliveryLog.advance(record, event(DeliveryState.Opened), later).map(_.updatedAt), Some(later))
  }

  test("an event ranking no higher leaves the record") {
    val delivered = record.copy(state = DeliveryState.Delivered)
    assertEquals(DeliveryLog.advance(delivered, event(DeliveryState.Sent), at), None)
    assertEquals(DeliveryLog.advance(delivered, event(DeliveryState.Delivered), at), None)
    assertEquals(DeliveryLog.advance(delivered, event(DeliveryState.Bounced), at), None)
    assertEquals(DeliveryLog.advance(record.copy(state = DeliveryState.Bounced), event(DeliveryState.Delivered), at), None)
  }
}
