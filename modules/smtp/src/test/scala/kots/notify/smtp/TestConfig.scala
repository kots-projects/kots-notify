package kots.notify.smtp

import cats.effect.IO
import cats.syntax.all._
import kots.notify.{DeliveryOutcome, Recipient}

import java.lang.management.ManagementFactory
import java.time.Duration

/** The configuration every suite starts from, varied by `copy`. */
object TestConfig {

  def of(host: String, port: Int): SmtpConfig =
    SmtpConfig(host, port, "desk@example.test", Duration.ofSeconds(10), "client.example.test", "appointment.ics", None, SmtpSecurity.Plain)

  val ada: Recipient = Recipient.email("ada@example.test").fold(sys.error, identity)

  /** The outcomes of `times` sends after one, and the descriptors left open. */
  def leftOpen(send: IO[DeliveryOutcome], times: Int): IO[(List[DeliveryOutcome], Long)] = {
    val descriptors = IO(ManagementFactory.getOperatingSystemMXBean.asInstanceOf[com.sun.management.UnixOperatingSystemMXBean].getOpenFileDescriptorCount)
    send *> (descriptors, send.replicateA(times), descriptors).mapN((before, outcomes, after) => (outcomes, after - before))
  }
}
