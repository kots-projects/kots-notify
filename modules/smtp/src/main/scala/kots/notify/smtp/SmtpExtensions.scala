package kots.notify.smtp

import cats.data.NonEmptyList
import kots.notify.RefusalKind

/** One command, the reply code it must get, and what a refusal of it is. */
private[smtp] final case class SmtpStep(command: String, expected: Int, refusal: RefusalKind) {
  override def toString: String = s"SmtpStep(${command.takeWhile(_ != ' ')}, $expected)"
}

/** A login mechanism: the steps that present the credentials. */
private[smtp] sealed abstract class SmtpMechanism(val name: String) extends Product with Serializable {
  def exchange(credentials: SmtpCredentials): NonEmptyList[SmtpStep]
}

private[smtp] object SmtpMechanism {

  case object Plain extends SmtpMechanism("PLAIN") {
    def exchange(credentials: SmtpCredentials): NonEmptyList[SmtpStep] =
      NonEmptyList.one(
        SmtpStep(s"AUTH PLAIN ${SmtpMail.base64(s"\u0000${credentials.user}\u0000${credentials.password}")}", SmtpCode.Authenticated, RefusalKind.Credentials),
      )
  }

  case object Login extends SmtpMechanism("LOGIN") {
    def exchange(credentials: SmtpCredentials): NonEmptyList[SmtpStep] =
      NonEmptyList.of(
        SmtpStep("AUTH LOGIN", SmtpCode.Challenge, RefusalKind.Credentials),
        SmtpStep(SmtpMail.base64(credentials.user), SmtpCode.Challenge, RefusalKind.Credentials),
        SmtpStep(SmtpMail.base64(credentials.password), SmtpCode.Authenticated, RefusalKind.Credentials),
      )
  }

  /** The mechanisms this client speaks, most preferred first. */
  val Preferred: List[SmtpMechanism] = List(Plain, Login)
}

/** What a server offers after EHLO, one keyword line each. */
private[smtp] final case class SmtpExtensions(offered: List[String]) {

  private val keywords = offered.map(_.toUpperCase)

  def startTls: Boolean = keywords.contains("STARTTLS")

  /** The mechanism to log in with, the most preferred the server offers. */
  def mechanism: Option[SmtpMechanism] = {
    val auth = keywords.filter(k => k.startsWith("AUTH ") || k.startsWith("AUTH=")).flatMap(_.drop(5).split(' ')).toSet
    SmtpMechanism.Preferred.find(mechanism => auth.contains(mechanism.name))
  }
}

private[smtp] object SmtpExtensions {

  /** The extensions an EHLO reply names after its greeting line. */
  def of(reply: SmtpReply): SmtpExtensions = SmtpExtensions(reply.lines.drop(1))
}
