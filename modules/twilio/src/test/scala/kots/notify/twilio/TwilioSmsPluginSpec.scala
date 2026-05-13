package kots.notify.twilio

import cats.effect.unsafe.implicits.global
import kots.notify.{Channel, DeliveryOutcome, Recipient, RenderedMessage}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.time.Duration
import java.util.Base64

/** SMS over the Twilio messages API, driven against a target on a port the kernel allocates. */
class TwilioSmsPluginSpec extends munit.FunSuite {

  private val message = RenderedMessage("Booking reminder", "Check-up with Dr A on 2026-10-02T09:00Z")

  private def pluginFor(baseUri: String, timeout: Duration = Duration.ofSeconds(10)) =
    new TwilioSmsPlugin(TwilioConfig("AC1", "token1", "+441234000000", baseUri, timeout))

  test("a delivered sms posts the message to the account's messages endpoint") {
    val server = new kots.notify.TestHttpServer(201).start()
    try {
      val recipient = Recipient.sms("+44 7700 900123").toOption.get
      assertEquals(pluginFor(server.baseUri).send(recipient, message).unsafeRunSync(), DeliveryOutcome.Delivered)
      val request = server.requests
      assertEquals(request.size, 1)
      assertEquals(request.head.method, "POST")
      assertEquals(request.head.path, "/2010-04-01/Accounts/AC1/Messages.json")
      assertEquals(request.head.contentType, "application/x-www-form-urlencoded")
      assert(request.head.body.contains("To=%2B447700900123"), request.head.body)
      assert(request.head.body.contains("From=%2B441234000000"), request.head.body)
      assert(request.head.body.contains("Check-up"), request.head.body)
    } finally server.stop()
  }

  test("the request carries the account credentials as basic authorization") {
    val server = new kots.notify.TestHttpServer(201).start()
    try {
      val recipient = Recipient.sms("+447700900123").toOption.get
      pluginFor(server.baseUri).send(recipient, message).unsafeRunSync()
      val expected = Base64.getEncoder.encodeToString("AC1:token1".getBytes(StandardCharsets.UTF_8))
      assertEquals(server.requests.head.authorization, s"Basic $expected")
    } finally server.stop()
  }

  test("the plugin serves the sms channel") {
    assertEquals(pluginFor("http://127.0.0.1:1", Duration.ofSeconds(1)).channel, Channel.Sms)
  }

  test("an api that answers with an error status is a refusal, not a delivery") {
    val server = new kots.notify.TestHttpServer(401).start()
    try {
      val recipient = Recipient.sms("+447700900123").toOption.get
      assertEquals(pluginFor(server.baseUri).send(recipient, message).unsafeRunSync(), DeliveryOutcome.Refused("twilio answered 401"))
    } finally server.stop()
  }

  test("an api that is not there is a refusal, not a raise") {
    val server = new kots.notify.TestHttpServer(201).start()
    val offline = new kots.notify.TestHttpServer(201).start()
    val refusedAt = offline.baseUri
    offline.stop()
    try {
      val recipient = Recipient.sms("+447700900123").toOption.get
      val outcome = pluginFor(refusedAt, Duration.ofMillis(500)).send(recipient, message).unsafeRunSync()
      assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString)
    } finally server.stop()
  }
}