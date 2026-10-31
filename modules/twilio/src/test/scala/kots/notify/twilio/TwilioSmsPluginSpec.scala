package kots.notify.twilio

import cats.effect.IO
import kots.http.{Address, Client, FakeClient}
import kots.http.testkit.{Answer, StubServer}
import kots.notify.{Channel, DeliveryOutcome, Recipient, RefusalKind, RenderedMessage}
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets
import java.time.Duration
import java.util.Base64

/** SMS over the Twilio messages API, driven against a stub that answers as told. */
class TwilioSmsPluginSpec extends CatsEffectSuite {

  private val stub = ResourceFunFixture(StubServer.resource)

  private val client = ResourceSuiteLocalFixture("client", Client.resource(Duration.ofSeconds(10)))

  override def munitFixtures = List(client)

  private val message = RenderedMessage("Booking reminder", "Check-up with Dr A on 2026-10-02T09:00Z")

  private val recipient = Recipient.sms("+44 7700 900123").fold(fail(_), identity)

  private def address(text: String): Address = Address.of(text).fold(fail(_), identity)

  private def plugin(base: String, timeout: Duration = Duration.ofSeconds(10)) =
    new TwilioSmsPlugin(TwilioConfig("AC1", "token1", "+441234000000", address(base), timeout), client())

  stub.test("a delivered sms posts the message as a form to the account's messages endpoint") { server =>
    (server.next(Answer.of(201, "{}")) *> plugin(server.baseUri).send(recipient, message)).product(server.take).map { case (outcome, query) =>
      assertEquals(outcome, DeliveryOutcome.Delivered)
      assertEquals((query.method, query.path), ("POST", "/2010-04-01/Accounts/AC1/Messages.json"))
      assertEquals(query.header("Content-Type"), Some("application/x-www-form-urlencoded"))
      assertEquals(query.body, "Body=Check-up%20with%20Dr%20A%20on%202026-10-02T09%3A00Z&From=%2B441234000000&To=%2B447700900123")
    }
  }

  stub.test("the request carries the account credentials as basic authorization") { server =>
    (server.next(Answer.of(201, "{}")) *> plugin(server.baseUri).send(recipient, message) *> server.take).map { query =>
      val expected = Base64.getEncoder.encodeToString("AC1:token1".getBytes(StandardCharsets.UTF_8))
      assertEquals(query.header("Authorization"), Some(s"Basic $expected"))
    }
  }

  stub.test("an account id that would climb the path stays one segment") { server =>
    val climbing = new TwilioSmsPlugin(TwilioConfig("../AC1", "token1", "+441234000000", address(server.baseUri), Duration.ofSeconds(10)), client())
    (server.next(Answer.of(201, "{}")) *> climbing.send(recipient, message) *> server.take)
      .map(query => assertEquals(query.path, "/2010-04-01/Accounts/..%2FAC1/Messages.json"))
  }

  stub.test("the message sid of the reply names the accepted message for callbacks") { server =>
    (server.next(Answer.of(201, """{"sid":"SM42","status":"queued"}""")) *> plugin(server.baseUri).submit(recipient, message))
      .map(submission => assertEquals(submission, kots.notify.Submission.Accepted(kots.notify.ProviderMessageId.parse("SM42").toOption)))
  }

  test("the plugin serves the sms channel") {
    assertEquals(plugin("http://127.0.0.1:1", Duration.ofSeconds(1)).channel, Channel.Sms)
  }

  stub.test("an api that answers with an error status is a refusal, not a delivery") { server =>
    (server.next(Answer.of(401, "{}")) *> plugin(server.baseUri).send(recipient, message))
      .map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("twilio answered 401", RefusalKind.Remote)))
  }

  test("an api that is not there is a refusal, not a raise") {
    StubServer.resource
      .use(server => IO.pure(server.baseUri))
      .flatMap(gone => plugin(gone, Duration.ofMillis(500)).send(recipient, message))
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a client that raises with no answer is unreachable, not a raise") {
    val broken = new Client { def send(request: kots.http.Request): IO[kots.http.Reply] = IO.raiseError(new IllegalStateException("no answer")) }
    new TwilioSmsPlugin(TwilioConfig("AC1", "token1", "+441234000000", address("http://127.0.0.1:1"), Duration.ofSeconds(1)), broken).send(recipient, message)
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("every message is sent through the client the plugin is given") {
    for {
      fake <- FakeClient.create
      shared = new TwilioSmsPlugin(TwilioConfig("AC1", "token1", "+441234000000", address("http://127.0.0.1:1"), Duration.ofSeconds(1)), fake)
      _ <- fake.next(kots.http.Reply.of(201, "{}"))
      _ <- fake.next(kots.http.Reply.of(201, "{}"))
      outcomes <- shared.send(recipient, message).product(shared.send(recipient, message))
      sent <- fake.requests
    } yield {
      assertEquals(outcomes, (DeliveryOutcome.Delivered, DeliveryOutcome.Delivered))
      assertEquals(sent.map(_.address.uri.getPath), List("/2010-04-01/Accounts/AC1/Messages.json", "/2010-04-01/Accounts/AC1/Messages.json"))
    }
  }

  test("a config shown as text carries no auth token") {
    val shown = TwilioConfig("AC1", "auth-secret-77", "+441234000000", address("http://127.0.0.1:1"), Duration.ofSeconds(1)).toString
    assert(!shown.contains("auth-secret-77"), shown)
  }
}
