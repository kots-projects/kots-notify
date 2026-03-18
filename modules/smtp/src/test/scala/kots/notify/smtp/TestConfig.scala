package kots.notify.smtp

import kots.notify.Recipient

import java.time.Duration

/** The configuration every suite starts from, varied by `copy`. */
object TestConfig {

  def of(host: String, port: Int): SmtpConfig =
    SmtpConfig(host, port, "desk@example.test", Duration.ofSeconds(10), "client.example.test", "appointment.ics", None, SmtpSecurity.Plain)

  val ada: Recipient = Recipient.email("ada@example.test").fold(sys.error, identity)
}
