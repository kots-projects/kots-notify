package kots.notify

import cats.Monad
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
final class ReminderSweep[F[_]: Monad, A, N](
    due: ReminderDue[F, A],
    contacts: ReminderContacts[F, A],
    render: (A, ReminderParty) => N,
    notifier: NotificationPort[F, N],
) {

  def run(from: Instant, until: Instant): F[Int] =
    due.due(from, until).flatMap { appointments =>
      appointments.foldLeft(Monad[F].pure(0)) { (carried, appointment) =>
        carried.flatMap(count => remind(appointment).map(sent => count + (if (sent) 1 else 0)))
      }
    }

  private def remind(appointment: A): F[Boolean] =
    contacts.of(appointment).flatMap {
      case None => Monad[F].pure(false)
      case Some(party) =>
        notifier.notify(party.recipient, render(appointment, party)).map(_.isRight)
    }
}

object ReminderSweep {
  def of[F[_]: Monad, A, N](
      due: ReminderDue[F, A],
      contacts: ReminderContacts[F, A],
      render: (A, ReminderParty) => N,
      notifier: NotificationPort[F, N],
  ): ReminderSweep[F, A, N] = new ReminderSweep[F, A, N](due, contacts, render, notifier)
}