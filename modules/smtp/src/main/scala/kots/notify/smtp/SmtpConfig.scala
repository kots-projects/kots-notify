package kots.notify.smtp

import java.time.Duration
import javax.net.ssl.SSLContext

/** A login whose password never shows when printed. */
final case class SmtpCredentials(user: String, password: String) {
  override def toString: String = s"SmtpCredentials($user, ***)"
}

/** How a conversation is protected: in the clear, upgraded, or encrypted from the start. */
sealed abstract class SmtpSecurity extends Product with Serializable

object SmtpSecurity {

  case object Plain extends SmtpSecurity

  final case class StartTls(context: SSLContext) extends SmtpSecurity

  final case class Tls(context: SSLContext) extends SmtpSecurity
}

/** Where the server is, who sends, and how the client introduces itself. */
final case class SmtpConfig(
    host: String,
    port: Int,
    from: String,
    timeout: Duration,
    client: String,
    attachment: String,
    credentials: Option[SmtpCredentials],
    security: SmtpSecurity,
)
