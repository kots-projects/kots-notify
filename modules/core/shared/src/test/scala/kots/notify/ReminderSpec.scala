package kots.notify

import munit.FunSuite

import java.time.Duration
import java.time.Instant

/** The sweep: what falls due, who is reminded about it, and how many were told. */
class ReminderSpec extends FunSuite {

  private type E[A] = Either[Throwable, A]

  import ReminderSpec.{Said, Slot}

  private val from = Instant.parse("2026-10-02T08:00:00Z")
  private val until = Instant.parse("2026-10-02T10:00:00Z")
  private val lead = Duration.ofHours(24)

  private final class Due(held: List[Slot]) extends ReminderDue[E, Slot] {
    def due(from: Instant, until: Instant): E[List[Slot]] = Right(held)
  }

  private final class Contacts(known: Map[String, ReminderParty]) extends ReminderContacts[E, Slot] {
    def of(appointment: Slot): E[Option[ReminderParty]] = Right(known.get(appointment.id))
  }

  private final class RecordingNotifier(refusal: Option[NotificationRefusal]) extends TrackedNotificationPort[E, Said] {
    var told: List[(Recipient, Said)] = Nil
    var ids: List[MessageId] = Nil
    def notify(id: MessageId, recipient: Recipient, notification: Said): E[Either[NotificationRefusal, DeliveryRecord]] = {
      told = (recipient, notification) :: told
      ids = id :: ids
      Right(refusal.toLeft(sent(id, recipient)))
    }
  }

  private def sent(id: MessageId, recipient: Recipient): DeliveryRecord =
    DeliveryRecord(id, recipient.channel, recipient.address, None, DeliveryState.Sent, None, from, from)

  private def party(channel: Channel, address: String): ReminderParty =
    ReminderParty(Recipient.parse(channel, address).toOption.get, Map("service" -> "Check-up"), "en")

  private def sweepOf(
      due: List[Slot],
      known: Map[String, ReminderParty],
      notifier: TrackedNotificationPort[E, Said],
  ): ReminderSweep[E, Slot, Said] =
    ReminderSweep.of[E, Slot, Said](new Due(due), new Contacts(known), a => MessageId.parse(s"reminder-${a.id}").toOption.get, (_, p) => Said(p.arguments("service")), notifier)

  test("a reminder is owed the moment the slot starts, less the lead the tenant asks for") {
    assertEquals(Reminder.dueAt(Instant.parse("2026-10-03T09:00:00Z"), lead), Instant.parse("2026-10-02T09:00:00Z"))
  }

  test("a window holds the reminders owed inside it and leaves the rest out") {
    assert(Reminder.fallsIn(Instant.parse("2026-10-03T09:00:00Z"), lead, from, until))
    assert(!Reminder.fallsIn(Instant.parse("2026-10-01T09:00:00Z"), lead, from, until))
    assert(!Reminder.fallsIn(Instant.parse("2026-10-05T09:00:00Z"), lead, from, until))
    assert(!Reminder.fallsIn(from, lead, from, until))
  }

  test("a sweep tells every party it knows and counts the ones it told") {
    val notifier = new RecordingNotifier(None)
    val sweep = sweepOf(List(Slot("a"), Slot("b")), Map("a" -> party(Channel.Email, "ada@example.test")), notifier)
    assertEquals(sweep.run(from, until), Right(1))
    assertEquals(notifier.told.size, 1)
    assertEquals(notifier.told.head._2.subject, "Check-up")
  }

  test("an appointment with no party recorded is not reminded and not counted") {
    val notifier = new RecordingNotifier(None)
    val sweep = sweepOf(List(Slot("a")), Map.empty[String, ReminderParty], notifier)
    assertEquals(sweep.run(from, until), Right(0))
    assertEquals(notifier.told, Nil)
  }

  test("a refused notification is not counted, so the sweep answers what was told") {
    val notifier = new RecordingNotifier(Some(NotificationRefusal.NoPluginFor(Channel.Email)))
    val sweep = sweepOf(List(Slot("a")), Map("a" -> party(Channel.Email, "ada@example.test")), notifier)
    assertEquals(sweep.run(from, until), Right(0))
    assertEquals(notifier.told.size, 1)
  }

  test("one notification that fails leaves the others sent") {
    val boom = new RuntimeException("down")
    val notifier = new TrackedNotificationPort[E, Said] {
      def notify(id: MessageId, recipient: Recipient, notification: Said): E[Either[NotificationRefusal, DeliveryRecord]] =
        if (recipient.address == "bad@example.test") Left(boom) else Right(Right(sent(id, recipient)))
    }
    val known = Map("a" -> party(Channel.Email, "bad@example.test"), "b" -> party(Channel.Email, "ada@example.test"))
    assertEquals(sweepOf(List(Slot("a"), Slot("b")), known, notifier).run(from, until), Right(1))
  }

  test("a report tells what was sent, what had no party, what was refused and what failed") {
    val refusal = NotificationRefusal.NoPluginFor(Channel.Sms)
    val boom = new RuntimeException("down")
    val notifier = new TrackedNotificationPort[E, Said] {
      def notify(id: MessageId, recipient: Recipient, notification: Said): E[Either[NotificationRefusal, DeliveryRecord]] =
        recipient.address match {
          case "bad@example.test" => Left(boom)
          case "+447700900123"    => Right(Left(refusal))
          case _                  => Right(Right(sent(id, recipient)))
        }
    }
    val known = Map(
      "a" -> party(Channel.Email, "bad@example.test"),
      "b" -> party(Channel.Email, "ada@example.test"),
      "c" -> party(Channel.Sms, "+447700900123"),
    )
    val slots = List(Slot("a"), Slot("b"), Slot("c"), Slot("d"))
    assertEquals(sweepOf(slots, known, notifier).report(from, until), Right(SweepReport(sent = 1, unknown = 1, refused = List(refusal), failed = 1)))
  }

  test("a reminder keeps its message id across sweeps so a re-run cannot send it twice") {
    val notifier = new RecordingNotifier(None)
    val sweep = sweepOf(List(Slot("a")), Map("a" -> party(Channel.Email, "ada@example.test")), notifier)
    sweep.run(from, until)
    sweep.run(from, until)
    assertEquals(notifier.ids.map(_.value), List("reminder-a", "reminder-a"))
  }

  test("a window with nothing due is answered zero and nobody is told") {
    val notifier = new RecordingNotifier(None)
    val sweep = sweepOf(Nil, Map.empty[String, ReminderParty], notifier)
    assertEquals(sweep.run(from, until), Right(0))
    assertEquals(notifier.told, Nil)
  }
}
private object ReminderSpec {

  final case class Slot(id: String)

  final case class Said(subject: String)
}
