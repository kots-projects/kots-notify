package kots.notify

import kots.plugin.Plugins

/** One channel's way of delivering a notification, each with the channel it serves. */
trait NotificationPlugin[F[_]] {
  def channel: Channel
  def send(recipient: Recipient, message: RenderedMessage): F[DeliveryOutcome]
}

object NotificationPlugins {

  /** The registered plugins, the last registration for a channel winning. */
  def of[F[_]](registered: Seq[NotificationPlugin[F]]): NotificationPlugins[F] =
    Plugins.of(registered)(_.channel)
}
