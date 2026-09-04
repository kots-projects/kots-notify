package kots.notify

import java.time.Duration
import java.time.Instant

/** When a reminder is owed, given how far ahead the tenant asks for it. */
object Reminder {

  /** The moment a reminder for a slot starting at `startsAt` is owed. */
  def dueAt(startsAt: Instant, lead: Duration): Instant = startsAt.minus(lead)

  /** Whether that moment falls inside the window being answered for. */
  def fallsIn(startsAt: Instant, lead: Duration, from: Instant, until: Instant): Boolean = {
    val at = dueAt(startsAt, lead)
    !at.isBefore(from) && at.isBefore(until)
  }
}
