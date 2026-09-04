package kots.notify

import munit.FunSuite

import java.time.Duration
import java.time.Instant

/** When a reminder is owed, and which window holds it. */
class ReminderSpec extends FunSuite {

  private val from = Instant.parse("2026-10-02T08:00:00Z")
  private val until = Instant.parse("2026-10-02T10:00:00Z")
  private val lead = Duration.ofHours(24)

  test("a reminder is owed the moment the slot starts, less the lead the tenant asks for") {
    assertEquals(Reminder.dueAt(Instant.parse("2026-10-03T09:00:00Z"), lead), Instant.parse("2026-10-02T09:00:00Z"))
  }

  test("a window holds the reminders owed inside it and leaves the rest out") {
    assert(Reminder.fallsIn(Instant.parse("2026-10-03T09:00:00Z"), lead, from, until))
    assert(!Reminder.fallsIn(Instant.parse("2026-10-01T09:00:00Z"), lead, from, until))
    assert(!Reminder.fallsIn(Instant.parse("2026-10-05T09:00:00Z"), lead, from, until))
    assert(!Reminder.fallsIn(from, lead, from, until))
  }
}
