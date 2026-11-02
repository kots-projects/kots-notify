package kots.notify.twilio

import cats.effect.IO
import cats.syntax.all._
import kots.http.{Address, Body, Client, FakeClient, Reply}
import kots.http.testkit.{Answer, StubServer}
import kots.notify.{DeliveryOutcome, ProviderMessageId, Recipient, RenderedMessage, Submission}
import munit.CatsEffectSuite

import java.time.Duration
import scala.io.{Codec, Source}

class TwilioCallbackAddressSpec extends CatsEffectSuite {

  private val created: String = {
    val source = Source.fromResource("messages/created.json")(Codec.UTF8)
    try source.mkString.trim
    finally source.close()
  }

  private val message = RenderedMessage("Booking reminder", "Check-up on 2026-10-02T09:00Z")

  private val recipient = Recipient.sms("+15558675310").fold(fail(_), identity)

  private val config = TwilioConfig("AC1", "token1", "+15557122661", Address.of("https://api.example.test").fold(fail(_), identity), Duration.ofSeconds(1))

  private def address(raw: String) = CallbackAddress.parse(raw).fold(refusal => fail(refusal.toString), identity)

  private val plain = List("Body" -> "Check-up on 2026-10-02T09:00Z", "From" -> "+15557122661", "To" -> "+15558675310")

  private def sent(plugin: FakeClient => TwilioSmsPlugin): IO[(Submission, List[kots.http.Request])] =
    for {
      fake <- FakeClient.create
      _ <- fake.next(Reply.of(201, created))
      submission <- plugin(fake).submit(recipient, message)
      requests <- fake.requests
    } yield (submission, requests)

  private def form(request: kots.http.Request): List[(String, String)] =
    request.body match {
      case Body.Form(fields) => fields
      case other             => fail(other.toString)
    }

  test("a send with a callback address asks the provider to post the states there") {
    val callback = address("https://example.test/hooks/status?tenant=a%20b")
    sent(fake => new TwilioSmsPlugin(config, fake).reporting(callback)).map { case (submission, requests) =>
      assertEquals(submission, Submission.Accepted(ProviderMessageId.parse("SMaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa").toOption))
      assertEquals(requests.map(form), List(plain :+ ("StatusCallback" -> "https://example.test/hooks/status?tenant=a%20b")))
    }
  }

  test("a send with no callback address builds the request of the release before") {
    sent(fake => new TwilioSmsPlugin(config, fake)).map { case (submission, requests) =>
      assertEquals(submission, Submission.Accepted(ProviderMessageId.parse("SMaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa").toOption))
      assertEquals(requests.map(form), List(plain))
      assertEquals(requests.map(r => (r.address.toString, r.method.toString, r.timeout)), List(("https://api.example.test/2010-04-01/Accounts/AC1/Messages.json", kots.http.Method.Post.toString, Duration.ofSeconds(1))))
      assertEquals(requests.map(_.headers.map(h => h.name)), List(List("Accept", "Authorization")))
    }
  }

  test("the callback address travels url-encoded as the last field of the form") {
    val callback = address("https://example.test/hooks/status?a=b&c=d")
    (StubServer.resource, Client.resource(Duration.ofSeconds(10))).tupled.use { case (server, client) =>
      val plugin = new TwilioSmsPlugin(config.copy(base = Address.of(server.baseUri).fold(fail(_), identity), timeout = Duration.ofSeconds(10)), client)
      for {
        _ <- server.next(Answer.of(201, created))
        _ <- server.next(Answer.of(201, created))
        first <- plugin.reporting(callback).submit(recipient, message)
        withCallback <- server.take
        _ <- plugin.submit(recipient, message)
        without <- server.take
      } yield {
        assertEquals(first, Submission.Accepted(ProviderMessageId.parse("SMaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa").toOption))
        assertEquals(without.body, "Body=Check-up%20on%202026-10-02T09%3A00Z&From=%2B15557122661&To=%2B15558675310")
        assertEquals(withCallback.body, without.body + "&StatusCallback=https%3A%2F%2Fexample.test%2Fhooks%2Fstatus%3Fa%3Db%26c%3Dd")
        assertEquals((withCallback.method, withCallback.path), (without.method, without.path))
      }
    }
  }

  test("the address named last replaces an earlier one, and the first plugin keeps none") {
    val first = address("https://example.test/one")
    val second = address("https://example.test/two")
    for {
      fake <- FakeClient.create
      _ <- fake.next(Reply.of(201, created))
      _ <- fake.next(Reply.of(201, created))
      base = new TwilioSmsPlugin(config, fake)
      outcome <- base.reporting(first).reporting(second).send(recipient, message)
      _ <- base.submit(recipient, message)
      requests <- fake.requests
    } yield {
      assertEquals(outcome, DeliveryOutcome.Delivered)
      assertEquals(requests.map(form), List(plain :+ ("StatusCallback" -> "https://example.test/two"), plain))
    }
  }
}
