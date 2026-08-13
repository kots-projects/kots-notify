package kots.notify.telegram

import cats.effect.unsafe.implicits.global
import kots.notify.{Channel, DeliveryOutcome, Recipient, RenderedMessage, TestHttpServer}
import munit.FunSuite

import java.time.Duration

/** A message sent to a Telegram chat by a bot. */
class TelegramImPluginSpec extends munit.FunSuite {

  private val message = RenderedMessage("Booking cancelled", "Check-up with Dr A on 2026-10-02T09:00Z is cancelled.")
  private val timeout = Duration.ofSeconds(10)

  test("telegram posts the message to the bot's sendMessage endpoint") {
    val server = new TestHttpServer(200).start()
    try {
      val recipient = Recipient.telegram("123456").toOption.get
      assertEquals(new TelegramImPlugin(TelegramConfig("bot-1", server.baseUri, timeout)).send(recipient, message).unsafeRunSync(), DeliveryOutcome.Delivered)
      val request = server.requests
      assertEquals(request.size, 1)
      assertEquals(request.head.method, "POST")
      assertEquals(request.head.path, "/botbot-1/sendMessage")
      assertEquals(request.head.contentType, "application/json")
      assertEquals(request.head.authorization, "")
      assert(request.head.body.contains("\"chat_id\":\"123456\""), request.head.body)
      assert(request.head.body.contains("cancelled"), request.head.body)
    } finally server.stop()
  }

  test("the plugin serves the telegram channel") {
    assertEquals(new TelegramImPlugin(TelegramConfig("t", "http://127.0.0.1:1", Duration.ofSeconds(1))).channel, Channel.Telegram)
  }

  test("an api that answers with an error status is a refusal, not a delivery") {
    val server = new TestHttpServer(403).start()
    try {
      val recipient = Recipient.telegram("123456").toOption.get
      assertEquals(
        new TelegramImPlugin(TelegramConfig("t", server.baseUri, timeout)).send(recipient, message).unsafeRunSync(),
        DeliveryOutcome.Refused("telegram answered 403"),
      )
    } finally server.stop()
  }

  test("an api that is not there is a refusal, not a raise") {
    val offline = new TestHttpServer(200).start()
    val refusedAt = offline.baseUri
    offline.stop()
    val recipient = Recipient.telegram("123456").toOption.get
    val outcome = new TelegramImPlugin(TelegramConfig("t", refusedAt, Duration.ofMillis(500))).send(recipient, message).unsafeRunSync()
    assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
  }

  test("the payload names the chat and the text") {
    assertEquals(TelegramImPlugin.payload("123456", "one\ntwo"), """{"chat_id":"123456","text":"one\ntwo"}""")
  }
}