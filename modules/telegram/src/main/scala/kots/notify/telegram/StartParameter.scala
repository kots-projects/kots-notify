package kots.notify.telegram

/** The parameter of a start link: 1 to 64 of A-Z a-z 0-9 _ and -. */
final class StartParameter private (val value: String) extends AnyVal {
  override def toString: String = "StartParameter(***)"
}

object StartParameter {

  val MaxLength: Int = 64

  /** Why a text is no start parameter. */
  sealed abstract class Refusal extends Product with Serializable

  object Refusal {
    case object Empty extends Refusal
    case object TooLong extends Refusal
    case object Illegal extends Refusal
  }

  def parse(raw: String): Either[Refusal, StartParameter] =
    if (raw.isEmpty) Left(Refusal.Empty)
    else if (raw.length > MaxLength) Left(Refusal.TooLong)
    else if (raw.forall(Grammar.token)) Right(new StartParameter(raw))
    else Left(Refusal.Illegal)
}
