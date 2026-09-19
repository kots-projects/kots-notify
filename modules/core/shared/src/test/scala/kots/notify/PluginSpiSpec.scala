package kots.notify

import cats.Id
import munit.FunSuite

/** The plugin as the registry holds it, and what it refuses when a caller asks wrongly. */
class PluginSpiSpec extends FunSuite {

  private final class Refusing(val descriptor: PluginDescriptor) extends LoadedPlugin[Id] {
    def invoke(capability: String, arguments: Map[String, String]): Id[Either[PluginRefusal, String]] =
      Left(PluginRefusal.MissingCapability(descriptor.name, capability))
  }

  private final class Answering(val descriptor: PluginDescriptor) extends LoadedPlugin[Id] {
    def invoke(capability: String, arguments: Map[String, String]): Id[Either[PluginRefusal, String]] =
      Right(PluginSpiSpec.Capabilities.getOrElse(capability, capability))
  }

  private def descriptorOf(name: String, capabilities: Set[String] = Set("notify.email")): PluginDescriptor =
    PluginDescriptor(name, PluginKind.Notification, "1", capabilities, Set.empty)

  test("a plugin whose name parses is registered under its own descriptor") {
    val registry = new PluginSpiSpec.Recording
    assertEquals(new PluginLoad[Id](registry).load(new Answering(descriptorOf("notification.email"))), Right(descriptorOf("notification.email")))
    assertEquals(registry.registered.size, 1)
  }

  test("a name a registry cannot be keyed on is refused before it is registered") {
    val registry = new PluginSpiSpec.Recording
    assertEquals(
      new PluginLoad[Id](registry).load(new Answering(descriptorOf("Notification Email"))),
      Left(PluginRefusal.UnparseableName("Notification Email")),
    )
    assertEquals(registry.registered, Nil)
  }

  test("a name that is empty, or starts or ends with a hyphen, is refused") {
    assert(PluginName.parse("   ").isLeft)
    assert(PluginName.parse("-lead").isLeft)
    assert(PluginName.parse("trail-").isLeft)
    assertEquals(PluginName.parse("  desk.mail  ").toOption.get.value, "desk.mail")
    assert(PluginName.parse("desk mail").isLeft)
  }

  test("a plugin is offered under the capability it declares, and under nothing else") {
    val registry = new PluginSpiSpec.Recording
    val load = new PluginLoad[Id](registry)
    load.load(new Answering(descriptorOf("notification.email", Set("notify.email", "notify.sms"))))
    load.load(new Answering(descriptorOf("notification.sms", Set("notify.sms"))))
    assertEquals(registry.offering("notify.sms").size, 2)
    assertEquals(registry.offering("notify.email").size, 1)
    assertEquals(registry.offering("notify.push"), Nil)
  }

  test("a registered plugin answers with what the capability names") {
    assertEquals(new Answering(descriptorOf("notification.email")).invoke("notify.email", Map.empty), Right("delivered"))
    assertEquals(new Answering(descriptorOf("notification.email")).invoke("notify.push", Map.empty), Right("notify.push"))
  }

  test("a plugin asked for something it does not declare says so") {
    val refusing = new Refusing(descriptorOf("notification.email"))
    assertEquals(refusing.invoke("notify.sms", Map.empty), Left(PluginRefusal.MissingCapability("notification.email", "notify.sms")))
  }

  test("the four plugin kinds are the ones the decision fixed") {
    assertEquals(PluginKind.Notification.name, "Notification")
    assertEquals(PluginKind.Calendar.name, "Calendar")
    assertEquals(PluginKind.Agent.name, "Agent")
    assertEquals(PluginKind.Integration.name, "Integration")
  }
}

object PluginSpiSpec {

  val Capabilities: Map[String, String] = Map("notify.email" -> "delivered", "notify.sms" -> "delivered")

  final class Recording extends PluginRegistry[Id] {
    var registered: List[LoadedPlugin[Id]] = Nil
    def register(plugin: LoadedPlugin[Id]): Id[PluginDescriptor] = {
      registered = registered :+ plugin
      plugin.descriptor
    }
    def offering(capability: String): Id[List[LoadedPlugin[Id]]] =
      registered.filter(_.descriptor.capabilities.contains(capability))
  }
}