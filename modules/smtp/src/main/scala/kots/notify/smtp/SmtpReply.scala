package kots.notify.smtp

import cats.effect.IO
import cats.syntax.all._
import kots.notify.RefusalKind

/** One reply: its code and the text of each of its lines. */
private[smtp] final case class SmtpReply(code: Int, lines: List[String]) {
  override def toString: String = lines.map(line => s"$code $line").mkString(" / ")
}

private[smtp] object SmtpReply {

  /** One reply, read line by line from `next` until the line that ends it. */
  def read(next: IO[Option[String]]): IO[SmtpReply] =
    (Option.empty[Int], List.empty[String]).tailRecM { case (expected, held) =>
      next.flatMap {
        case None                                           => IO.raiseError(SmtpFailure.Closed)
        case Some(line) if !line.take(3).matches("[0-9]{3}") => IO.raiseError(SmtpFailure.Garbled(line))
        case Some(line) =>
          val lineCode = line.take(3).toInt
          expected match {
            case Some(code) if code != lineCode => IO.raiseError(SmtpFailure.UnexpectedCode(code, line))
            case _ if line.lift(3).contains('-') =>
              IO.pure((Option(expected.getOrElse(lineCode)), line.drop(4) :: held).asLeft[SmtpReply])
            case _ => IO.pure(SmtpReply(lineCode, (line.drop(4) :: held).reverse).asRight)
          }
      }
    }
}

/** The reply codes a client acts on. */
private[smtp] object SmtpCode {
  /** What a refusal by `code` is, at a step whose lasting refusal is `step`. */
  def kind(code: Int, step: RefusalKind): RefusalKind =
    if (code == Unavailable) RefusalKind.Unreachable else if (code >= 500 && code <= 599) step else RefusalKind.Remote

  val Ready = 220
  val Closing = 221
  val Authenticated = 235
  val Ok = 250
  val Challenge = 334
  val Unavailable = 421
  val StartInput = 354
}
