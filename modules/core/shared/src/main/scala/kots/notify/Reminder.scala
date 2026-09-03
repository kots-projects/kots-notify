package kots.notify

import cats.MonadThrow
import cats.syntax.all._

import java.time.Duration
import java.time.Instant

/** Who one reminder goes to, the arguments it is worded with, and the locale to word it in. */
final case class ReminderParty(recipient: Recipient, arguments: Map[String, String], locale: String)

/** The appointments whose reminder falls due in a window, as the installation holds them. */
trait ReminderDue[F[_], A] {
  def due(from: Instant, until: Instant): F[List[A]]
}

/** The party to remind about one appointment, when the tenant knows one. */
trait ReminderContacts[F[_], A] {
  def of(appointment: A): F[Option[ReminderParty]]
}

/** When a reminder is owed, given how far ahead the tenant asks for it. */
object Reminder {

  /** The moment a reminder for a slot starting at `startsAt` is owed. */
  def dueAt(startsAt: Instant, lead: Duration): Instant = startsAt.minus(lead)

  /** Whether that moment falls inside the window a sweep is answering for. */
  def fallsIn(startsAt: Instant, lead: Duration, from: Instant, until: Instant): Boolean = {
    val at = dueAt(startsAt, lead)
    !at.isBefore(from) && at.isBefore(until)
  }
}

/** Sends the reminders a window owes, and answers how many it sent. */
final class ReminderSweep[F[_]: MonadThrow, A, N](
    due: ReminderDue[F, A],
    contacts: ReminderContacts[F, A],
    identify: A => MessageId,
    render: (A, ReminderParty) => N,
    notifier: TrackedNotificationPort[F, N],
) {

  def run(from: Instant, until: Instant): F[Int] = report(from, until).map(_.sent)

  /** What the window came to: told, unknown, refused with the reason, failed. */
  def report(from: Instant, until: Instant): F[SweepReport] =
    due.due(from, until).flatMap(_.traverse(a => remind(a).handleError(_ => Reminded.Failed))).map(_.foldMap(SweepReport.of))

  private def remind(appointment: A): F[Reminded] =
    contacts.of(appointment).flatMap {
      case None => (Reminded.Unknown: Reminded).pure[F]
      case Some(party) =>
        notifier.notify(identify(appointment), party.recipient, render(appointment, party)).map {
          case Right(_)      => Reminded.Sent
          case Left(refusal) => Reminded.Refused(refusal)
        }
    }
}

private sealed trait Reminded

private object Reminded {
  case object Sent extends Reminded
  case object Unknown extends Reminded
  final case class Refused(refusal: NotificationRefusal) extends Reminded
  case object Failed extends Reminded
}

/** What a sweep did: how many it told, and why the rest were not. */
final case class SweepReport(sent: Int, unknown: Int, refused: List[NotificationRefusal], failed: Int)

object SweepReport {
  val empty: SweepReport = SweepReport(0, 0, Nil, 0)

  implicit val monoid: cats.kernel.Monoid[SweepReport] = new cats.kernel.Monoid[SweepReport] {
    def empty: SweepReport = SweepReport.empty
    def combine(x: SweepReport, y: SweepReport): SweepReport =
      SweepReport(x.sent + y.sent, x.unknown + y.unknown, x.refused ++ y.refused, x.failed + y.failed)
  }

  private[notify] def of(reminded: Reminded): SweepReport = reminded match {
    case Reminded.Sent           => empty.copy(sent = 1)
    case Reminded.Unknown        => empty.copy(unknown = 1)
    case Reminded.Refused(found) => empty.copy(refused = List(found))
    case Reminded.Failed         => empty.copy(failed = 1)
  }
}

object ReminderSweep {
  def of[F[_]: MonadThrow, A, N](
      due: ReminderDue[F, A],
      contacts: ReminderContacts[F, A],
      identify: A => MessageId,
      render: (A, ReminderParty) => N,
      notifier: TrackedNotificationPort[F, N],
  ): ReminderSweep[F, A, N] = new ReminderSweep[F, A, N](due, contacts, identify, render, notifier)
}