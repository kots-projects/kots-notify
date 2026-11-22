package kots

/** The plugin SPI under the names this package gave it before it moved. */
package object notify {

  type PluginKind = kots.plugin.PluginKind
  val PluginKind: kots.plugin.PluginKind.type = kots.plugin.PluginKind

  type PluginDescriptor = kots.plugin.PluginDescriptor
  val PluginDescriptor: kots.plugin.PluginDescriptor.type = kots.plugin.PluginDescriptor

  type PluginRefusal = kots.plugin.PluginRefusal
  val PluginRefusal: kots.plugin.PluginRefusal.type = kots.plugin.PluginRefusal

  type LoadedPlugin[F[_]] = kots.plugin.LoadedPlugin[F]

  type PluginRegistry[F[_]] = kots.plugin.PluginRegistry[F]

  type PluginLoad[F[_]] = kots.plugin.PluginLoad[F]

  type PluginName = kots.plugin.PluginName
  val PluginName: kots.plugin.PluginName.type = kots.plugin.PluginName

  /** Where the notification plugins are looked up by the channel they serve. */
  type NotificationPlugins[F[_]] = kots.plugin.Plugins[Channel, NotificationPlugin[F]]
}
