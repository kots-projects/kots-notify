package kots.notify

/** One channel's way of delivering a notification, each with the channel it serves. */
trait NotificationPlugin[F[_]] {
  def channel: Channel
  def send(recipient: Recipient, message: RenderedMessage): F[DeliveryOutcome]
}

/** Where the notification plugins are looked up by the channel they serve. */
trait NotificationPlugins[F[_]] {
  def of(channel: Channel): Option[NotificationPlugin[F]]
}

object NotificationPlugins {

  /** The registered plugins, one per channel, the last registration for a channel winning. */
  def of[F[_]](registered: Seq[NotificationPlugin[F]]): NotificationPlugins[F] =
    new NotificationPlugins[F] {
      private val byChannel = registered.map(plugin => plugin.channel -> plugin).toMap

      def of(channel: Channel): Option[NotificationPlugin[F]] = byChannel.get(channel)
    }
}