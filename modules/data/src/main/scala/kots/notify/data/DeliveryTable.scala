package kots.notify.data

/** The table a delivery log is kept in: a plain identifier, and the script that creates it. */
final class DeliveryTable private (val name: String) {

  /** The statements that create the table and its indexes. */
  def schema: String =
    s"""CREATE TABLE $name (
       |  message_id text PRIMARY KEY,
       |  channel text NOT NULL,
       |  recipient text NOT NULL,
       |  provider_id text,
       |  state text NOT NULL CHECK (state IN ('sent', 'bounced', 'delivered', 'opened')),
       |  reason text,
       |  sent_at timestamptz NOT NULL,
       |  updated_at timestamptz NOT NULL
       |);
       |CREATE UNIQUE INDEX ${name}_provider ON $name (channel, provider_id) WHERE provider_id IS NOT NULL;
       |CREATE INDEX ${name}_recipient ON $name (channel, recipient, sent_at DESC);
       |""".stripMargin
}

object DeliveryTable {

  val Default: DeliveryTable = new DeliveryTable("delivery_log")

  def of(name: String): Either[String, DeliveryTable] =
    Either.cond(name.matches("[a-z_][a-z0-9_]{0,40}"), new DeliveryTable(name), s"not a plain identifier: $name")
}
