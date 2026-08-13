package kots.notify.slack

import cats.effect.unsafe.implicits.global
import kots.notify.{Channel, DeliveryOutcome, Recipient, RenderedMessage, TestHttpServer}
import munit.FunSuite

import java.time.Duration

/** A message posted to a Slack channel through the web API. */
class SlackImPluginSpec extends munit.FunSuite {

  private val message = RenderedMessage("Booking cancelled", "Check-up \"annual\" with Dr A on 2026-10-02T09:00Z is cancelled.")
  private val timeout = Duration.ofSeconds(10)

  test("slack posts the message to chat.postMessage with a bearer token") {
    val server = new TestHttpServer(200).start()
    try {
      val recipient = Recipient.slack("#bookings").toOption.get
      assertEquals(new SlackImPlugin(SlackConfig("xoxb-1", server.baseUri, timeout)).send(recipient, message).unsafeRunSync(), DeliveryOutcome.Delivered)
      val request = server.requests
      assertEquals(request.size, 1)
      assertEquals(request.head.method, "POST")
      assertEquals(request.head.path, "/api/chat.postMessage")
      assertEquals(request.head.authorization, "Bearer xoxb-1")
      assertEquals(request.head.contentType, "application/json")
      assert(request.head.body.contains("\"channel\":\"#bookings\""), request.head.body)
      assert(request.head.body.contains("cancelled"), request.head.body)
      assert(!request.head.body.contains("\n"), request.head.body)
    } finally server.stop()
  }

  test("a quotation mark inside the text is escaped, so the payload stays json") {
    val server = new TestHttpServer(200).start()
    try {
      val recipient = Recipient.slack("#bookings").toOption.get
      new SlackImPlugin(SlackConfig("t", server.baseUri, timeout)).send(recipient, message).unsafeRunSync()
      assert(server.requests.head.body.contains("\\\""), server.requests.head.body)
    } finally server.stop()
  }

  test("the plugin serves the slack channel") {
    assertEquals(new SlackImPlugin(SlackConfig("t", "http://127.0.0.1:1", Duration.ofSeconds(1))).channel, Channel.Slack)
  }

  test("an api that answers with an error status is a refusal, not a delivery") {
    val server = new TestHttpServer(403).start()
    try {
      val recipient = Recipient.slack("#bookings").toOption.get
      assertEquals(
        new SlackImPlugin(SlackConfig("t", server.baseUri, timeout)).send(recipient, message).unsafeRunSync(),
        DeliveryOutcome.Refused("slack answered 403"),
      )
    } finally server.stop()
  }

  test("an api that is not there is a refusal, not a raise") {
    val offline = new TestHttpServer(200).start()
    val refusedAt = offline.baseUri
    offline.stop()
    val recipient = Recipient.slack("#bookings").toOption.get
    val outcome = new SlackImPlugin(SlackConfig("t", refusedAt, Duration.ofMillis(500))).send(recipient, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
  }

  test("the payload names the channel, the text and the unfurled links flag") {
    assertEquals(SlackImPlugin.payload("#bookings", "one\ntwo"), """{"channel":"#bookings","text":"one\ntwo","unfurl_links":false}""")
  }
}