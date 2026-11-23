package kots.notify.smtp

import scala.util.control.NoStackTrace

/** Why a conversation stopped short of delivery. */
private[smtp] sealed abstract class SmtpFailure(val reason: String) extends Exception(reason) with NoStackTrace

private[smtp] object SmtpFailure {

  /** The server answered with a code the step did not expect. */
  final case class Rejected(reply: SmtpReply, expected: Int) extends SmtpFailure(s"smtp answered $reply, expected $expected")

  /** The server does not offer what the configuration asks for. */
  final case class Unsupported(wanted: String, offered: List[String])
      extends SmtpFailure(s"smtp offers no $wanted: ${offered.mkString(", ")}")

  /** The server answered a line that carries no reply code. */
  final case class Garbled(line: String) extends SmtpFailure(s"smtp answered no code: $line")

  final case class UnexpectedCode(reply: Int, line: String)
      extends SmtpFailure(s"smtp answered $line in a $reply reply")

  /** The server closed the connection mid-conversation. */
  case object Closed extends SmtpFailure("smtp closed the connection")
}
