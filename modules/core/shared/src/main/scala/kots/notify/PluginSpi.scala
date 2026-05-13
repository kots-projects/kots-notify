package kots.notify

import cats.Monad
import cats.syntax.all._

/** The plugin kinds a registry can hold, each with its own port. */
sealed abstract class PluginKind(val name: String) extends Product with Serializable

object PluginKind {

  case object Notification extends PluginKind("Notification")

  case object Calendar extends PluginKind("Calendar")

  case object Agent extends PluginKind("Agent")

  case object Integration extends PluginKind("Integration")
}

/** A plugin as the registry holds it: named, versioned, and declaring what it needs. */
final case class PluginDescriptor(
    name: String,
    kind: PluginKind,
    version: String,
    capabilities: Set[String],
    requires: Set[String],
)

/** What the registry could not do when a caller asked for a capability. */
sealed abstract class PluginRefusal extends Product with Serializable

object PluginRefusal {

  final case class NoSuchPlugin(name: String) extends PluginRefusal

  final case class WrongKind(name: String, kind: PluginKind) extends PluginRefusal

  final case class MissingCapability(name: String, capability: String) extends PluginRefusal

  final case class UnmetDependency(name: String, requires: String) extends PluginRefusal

  final case class UnparseableName(raw: String) extends PluginRefusal
}

/** One loaded plugin, found by the capability a caller asked for. */
trait LoadedPlugin[F[_]] {
  def descriptor: PluginDescriptor
  def invoke(capability: String, arguments: Map[String, String]): F[Either[PluginRefusal, String]]
}

/** Every plugin the process has loaded, indexed by what it can do. */
trait PluginRegistry[F[_]] {
  def register(plugin: LoadedPlugin[F]): F[PluginDescriptor]
  def offering(capability: String): F[List[LoadedPlugin[F]]]
}

/** What a plugin is allowed to depend on, decided before it is registered. */
final class PluginLoad[F[_]: Monad](registry: PluginRegistry[F]) {

  /** Registers a plugin whose name parses, so a registry cannot be keyed on an unusable string. */
  def load(plugin: LoadedPlugin[F]): F[Either[PluginRefusal, PluginDescriptor]] =
    PluginName.parse(plugin.descriptor.name) match {
      case Left(_)      => Monad[F].pure(Left[PluginRefusal, PluginDescriptor](PluginRefusal.UnparseableName(plugin.descriptor.name)))
      case Right(_)     => registry.register(plugin).map(_.asRight[PluginRefusal])
    }
}

/** A plugin name, parsed so a registry cannot be keyed on an unusable string. */
final class PluginName private (val value: String)

object PluginName {

  def parse(raw: String): Either[String, PluginName] = {
    val trimmed = raw.trim
    if (trimmed.isEmpty) Left("plugin name is empty")
    else if (!trimmed.forall(c => c.isLower || c.isDigit || c == '-' || c == '.')) Left(s"plugin name is not url-safe: $raw")
    else if (trimmed.startsWith("-") || trimmed.endsWith("-")) Left(s"plugin name is not url-safe: $raw")
    else Right(new PluginName(trimmed))
  }
}