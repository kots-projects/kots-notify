package kots.notify.whatsapp

import cats.effect.IO
import io.circe.parser
import kots.http.{Address, Client}
import kots.notify._
import munit.CatsEffectSuite

import java.time.Duration

/** The WhatsApp channel against a local server that implements the Cloud API messages contract. */
class WhatsAppPluginSpec extends CatsEffectSuite {

  private val client = ResourceSuiteLocalFixture("client", Client.resource(Duration.ofSeconds(10)))

  override def munitFixtures = List(client)

  private val stub = ResourceFunFixture(CloudApiStub.resource())

  private def address(text: String): Address = Address.of(text).fold(fail(_), identity)

  private def plugin(base: String, token: String = "EAAtoken", timeout: Duration = Duration.ofSeconds(10)) =
    new WhatsAppPlugin(WhatsAppConfig(token, "1055", "v21.0", address(base), timeout), client())

  private val to = Recipient.parse(WhatsAppChannel, "+34 600 000 000").fold(fail(_), identity)

  private val approved = RenderedMessage("", "Hola Ana", template = Some(TemplateReference("invite", "es_MX", List("Ana", "2027-03-01"))))

  stub.test("a template message is posted to the phone number's messages endpoint with the token") { server =>
    plugin(server.baseUri).submit(to, approved).map { submission =>
      assertEquals(submission, Submission.Accepted(ProviderMessageId.parse("wamid.STUB1").toOption))
      val json = server.received.head
      assertEquals(
        json,
        parser.parse(
          """{"messaging_product":"whatsapp","recipient_type":"individual","to":"+34600000000","type":"template",
            |"template":{"name":"invite","language":{"code":"es_MX"},
            |"components":[{"type":"body","parameters":[{"type":"text","text":"Ana"},{"type":"text","text":"2027-03-01"}]}]}}""".stripMargin,
        ).fold(throw _, identity),
      )
    }
  }

  stub.test("a template without parameters carries no components") { server =>
    val bare = RenderedMessage("", "x", template = Some(TemplateReference("hello_world", "en_US", Nil)))
    plugin(server.baseUri).send(to, bare).map { outcome =>
      assertEquals(outcome, DeliveryOutcome.Delivered)
      assertEquals(server.received.head.hcursor.downField("template").downField("components").succeeded, false)
    }
  }

  test("the plugin serves the whatsapp channel") {
    assertEquals(plugin("http://127.0.0.1:1").channel, WhatsAppChannel)
  }

  test("a message without an approved template is refused before any request") {
    plugin("http://127.0.0.1:1").send(to, RenderedMessage("", "free text")).map { outcome =>
      assertEquals(outcome, DeliveryOutcome.Refused("whatsapp sends approved template messages only", RefusalKind.Local))
    }
  }

  stub.test("a wrong token is a refusal carrying the provider's error code") { server =>
    plugin(server.baseUri, token = "other").send(to, approved).map { outcome =>
      assertEquals(outcome, DeliveryOutcome.Refused("whatsapp answered 401 (error 190)", RefusalKind.Remote))
      assertEquals(server.received, Nil)
    }
  }

  stub.test("a recipient the provider refuses is a refusal with its code") { server =>
    val bare = Recipient.parse(WhatsAppChannel, "+99999999999999").fold(fail(_), identity)
    val wrongPhone = new WhatsAppPlugin(WhatsAppConfig("EAAtoken", "9999", "v21.0", address(server.baseUri), Duration.ofSeconds(5)), client())
    wrongPhone.send(bare, approved).map(outcome => assertEquals(outcome, DeliveryOutcome.Refused("whatsapp answered 404 (error 100)", RefusalKind.Remote)))
  }

  stub.test("an error reply that is not json is a refusal by status") { server =>
    val broken = new WhatsAppPlugin(WhatsAppConfig("EAAtoken", "1055", "v21.0", address(server.baseUri + "/nowhere"), Duration.ofSeconds(5)), client())
    broken.send(to, approved).map(outcome => assert(outcome.isInstanceOf[DeliveryOutcome.Refused], outcome.toString))
  }

  test("a client that raises with no answer is unreachable, not a raise") {
    val broken = new Client { def send(request: kots.http.Request): IO[kots.http.Reply] = IO.raiseError(new IllegalStateException("no answer")) }
    new WhatsAppPlugin(WhatsAppConfig("EAAtoken", "1055", "v21.0", address("http://127.0.0.1:1"), Duration.ofSeconds(1)), broken).send(to, approved)
      .map(outcome => assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString))
  }

  test("a server that is not there is a refusal, not a raise") {
    CloudApiStub.resource().use(s => IO.pure(s.baseUri)).flatMap(gone => plugin(gone, timeout = Duration.ofMillis(500)).send(to, approved)).map { outcome =>
      assertEquals(Some(outcome).collect { case DeliveryOutcome.Refused(_, kind) => kind }, Some[RefusalKind](RefusalKind.Unreachable), outcome.toString)
    }
  }

  test("a number is accepted in E.164 form with separators and refused otherwise") {
    assertEquals(WhatsAppChannel.address("+34 (600) 000-000"), Right("+34600000000"))
    List("34600000000", "+0600000000", "+1", "+3460000000012345", "+34abc", "", "+34 600 000 000 x").foreach { raw =>
      assert(WhatsAppChannel.address(raw).isLeft, raw)
    }
    assertEquals(WhatsAppChannel.form, TemplateForm.Approved)
  }

  test("an approved template from the catalogue reaches the provider with its parameters in order") {
    import kots.i18n.Catalogue
    val files = Map(
      "es" -> """{"invite.approved": "Hola {guest}, fiesta el {date}"}""",
      "en" -> """{"invite.approved": "Hi {guest}, party on {date}"}""",
    )
    val locales = kots.i18n.Locales.of[String]("es", "en")(identity).fold(sys.error, identity)
    val templates = MessageTemplates.of(Catalogue.load(locales)(identity)(files.get).fold(p => sys.error(p.toString), identity))(identity)
    val key = TemplateKey.parse("invite").fold(sys.error, identity)
    CloudApiStub.resource().use { server =>
      val ready = templates.render(WhatsAppChannel, TemplateCall(key, "es", Map("guest" -> "Ana", "date" -> "1 de marzo"))).fold(r => fail(r.reason), identity)
      plugin(server.baseUri).submit(to, ready).map { _ =>
        val texts = server.received.head.hcursor.downField("template").downField("components").downArray.downField("parameters").as[List[io.circe.Json]].toOption.get.map(_.hcursor.get[String]("text"))
        assertEquals(texts, List(Right("Ana"), Right("1 de marzo")))
      }
    }
  }

  test("a config shown as text carries no access token") {
    val shown = WhatsAppConfig("EAA-secret-77", "1055", "v21.0", address("http://127.0.0.1:1"), Duration.ofSeconds(1)).toString
    assert(!shown.contains("EAA-secret-77"), shown)
  }
}
