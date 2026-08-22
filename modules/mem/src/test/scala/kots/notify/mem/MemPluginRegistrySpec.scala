package kots.notify.mem

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.syntax.all._
import kots.plugin.{LoadedPlugin, PluginRegistry}
import kots.plugin.testkit.PluginRegistrySuite

/** The registry this process holds its plugins in, held to the contract. */
class MemPluginRegistrySpec extends PluginRegistrySuite {

  def emptyRegistry: IO[PluginRegistry[IO]] =
    MemPluginRegistry.of[IO](Ref.of[IO, List[LoadedPlugin[IO]]](Nil)).widen
}
