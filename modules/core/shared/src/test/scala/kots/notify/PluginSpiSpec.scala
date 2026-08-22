package kots.notify

import cats.Id
import munit.FunSuite

/** The plugin SPI names this package keeps are the shared SPI's own. */
class PluginSpiSpec extends FunSuite {

  private final class Answering(val descriptor: PluginDescriptor) extends LoadedPlugin[Id] {
    def invoke(capability: String, arguments: Map[String, String]): Id[Either[PluginRefusal, String]] =
      Left(PluginRefusal.MissingCapability(descriptor.name, capability))
  }

  private final class Recording extends PluginRegistry[Id] {
    var registered: List[LoadedPlugin[Id]] = Nil
    def register(plugin: LoadedPlugin[Id]): Id[PluginDescriptor] = {
      registered = registered :+ plugin
      plugin.descriptor
    }
    def offering(capability: String): Id[List[LoadedPlugin[Id]]] = registered
  }

  private val descriptor: PluginDescriptor = PluginDescriptor("mail.out", PluginKind.Notification, "1", Set("mail.send"), Set.empty)

  test("a descriptor built here is the shared one") {
    val shared: kots.plugin.PluginDescriptor = descriptor
    assertEquals(shared.kind, kots.plugin.PluginKind.Notification)
  }

  test("a plugin loaded here is held by the shared registry port") {
    val registry = new Recording
    assertEquals(new PluginLoad[Id](registry).load(new Answering(descriptor)), Right(descriptor))
    assertEquals(new PluginLoad[Id](registry).load(new Answering(descriptor.copy(name = "Mail"))), Left(PluginRefusal.UnparseableName("Mail")))
    assertEquals(registry.registered.size, 1)
  }

  test("a refusal and a name parsed here are the shared ones") {
    val refusal: kots.plugin.PluginRefusal = new Answering(descriptor).invoke("sms.send", Map.empty).swap.toOption.get
    assertEquals(refusal, kots.plugin.PluginRefusal.MissingCapability("mail.out", "sms.send"))
    assertEquals(PluginName.parse("mail.out").map(_.value), Right("mail.out"))
  }
}
