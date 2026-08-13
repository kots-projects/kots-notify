package kots.notify.mem

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.effect.unsafe.implicits.global
import cats.syntax.all._
import kots.notify._
import munit.FunSuite

/** The registry this process holds its plugins in. */
class MemPluginRegistrySpec extends FunSuite {

  private final class Stub(val descriptor: PluginDescriptor) extends LoadedPlugin[IO] {
    def invoke(capability: String, arguments: Map[String, String]): IO[Either[PluginRefusal, String]] =
      IO.pure(Right("sent"))
  }

  private def descriptorOf(name: String, capabilities: Set[String]): PluginDescriptor =
    PluginDescriptor(name, PluginKind.Notification, "1", capabilities, Set.empty)

  private def empty: IO[MemPluginRegistry[IO]] =
    MemPluginRegistry.of[IO](Ref.of[IO, List[LoadedPlugin[IO]]](Nil))

  private def load(registry: MemPluginRegistry[IO], name: String, capabilities: Set[String]): IO[PluginDescriptor] =
    registry.register(new Stub(descriptorOf(name, capabilities)))

  test("a registered plugin is held and answered under its own descriptor") {
    val registry = empty.unsafeRunSync()
    val descriptor = load(registry, "notification.email", Set("notify.email")).unsafeRunSync()
    assertEquals(descriptor.name, "notification.email")
    assertEquals(registry.offering("notify.email").unsafeRunSync().map(_.descriptor), List(descriptor))
  }

  test("a plugin is offered under a capability it declares and under nothing else") {
    val registry = empty
      .flatTap(r => load(r, "notification.email", Set("notify.email")))
      .flatTap(r => load(r, "notification.sms", Set("notify.sms", "notify.email")))
      .unsafeRunSync()
    assertEquals(registry.offering("notify.email").unsafeRunSync().map(_.descriptor.name), List("notification.email", "notification.sms"))
    assertEquals(registry.offering("notify.sms").unsafeRunSync().map(_.descriptor.name), List("notification.sms"))
    assertEquals(registry.offering("notify.push").unsafeRunSync(), Nil)
  }

  test("a registry that has loaded nothing offers nothing") {
    assertEquals(empty.unsafeRunSync().offering("notify.email").unsafeRunSync(), Nil)
  }
}