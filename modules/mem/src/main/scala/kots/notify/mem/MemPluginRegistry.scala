package kots.notify.mem

import cats.Monad
import cats.effect.kernel.Ref
import cats.syntax.all._
import kots.plugin.{LoadedPlugin, PluginDescriptor, PluginRegistry}

/** The plugins this process has loaded, held for as long as the process runs. */
final class MemPluginRegistry[F[_]: Monad](state: Ref[F, List[LoadedPlugin[F]]]) extends PluginRegistry[F] {

  def register(plugin: LoadedPlugin[F]): F[PluginDescriptor] =
    state.update(_ :+ plugin).as(plugin.descriptor)

  def offering(capability: String): F[List[LoadedPlugin[F]]] =
    state.get.map(_.filter(_.descriptor.capabilities.contains(capability)))
}

object MemPluginRegistry {

  def of[F[_]: Monad](empty: F[Ref[F, List[LoadedPlugin[F]]]]): F[MemPluginRegistry[F]] =
    empty.map(new MemPluginRegistry[F](_))
}