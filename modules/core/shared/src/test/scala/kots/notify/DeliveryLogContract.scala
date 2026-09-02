package kots.notify

import cats.effect.IO
import cats.syntax.all._
import munit.CatsEffectSuite

import java.time.Instant

/** What every delivery log keeps: states that only move up, callbacks that may repeat. */
abstract class DeliveryLogContract extends CatsEffectSuite {

  def log: IO[DeliveryLog[IO]]

  private val at = Instant.parse("2027-03-01T10:00:00Z")

  private def mid(raw: String) = MessageId.parse(raw).fold(sys.error, identity)
  private def pid(raw: String) = ProviderMessageId.parse(raw).fold(sys.error, identity)

  protected def unique(prefix: String): String = s"$prefix-${java.util.UUID.randomUUID()}"

  private def record(id: String, provider: Option[String], to: String = "+34600000000", channel: Channel = Channel.Sms, sentAt: Instant = at) =
    DeliveryRecord(mid(id), channel, to, provider.map(pid), DeliveryState.Sent, None, sentAt, sentAt)

  private def event(provider: String, state: DeliveryState, when: Option[Instant] = None, reason: Option[String] = None) =
    DeliveryEvent(pid(provider), state, when, reason)

  test("a sent message is read back by its id") {
    val id = unique("m")
    for {
      l <- log
      kept <- l.sent(record(id, Some(unique("p"))))
      read <- l.message(mid(id))
      missing <- l.message(mid(unique("none")))
    } yield {
      assertEquals(read, Some(kept))
      assertEquals(missing, None)
      assertEquals(kept.state, DeliveryState.Sent)
    }
  }

  test("a message logged twice keeps its first record") {
    val id = unique("m")
    val first = record(id, Some(unique("p")))
    for {
      l <- log
      _ <- l.sent(first)
      again <- l.sent(record(id, Some(unique("q")), to = "+1"))
    } yield assertEquals(again, first)
  }

  test("a claim is won once, then answers the record held") {
    val id = unique("m")
    val first = record(id, None)
    for {
      l <- log
      won <- l.claim(first)
      lost <- l.claim(record(id, None, to = "+1"))
      read <- l.message(mid(id))
    } yield {
      assertEquals(won, None)
      assertEquals(lost, Some(first))
      assertEquals(read, Some(first))
    }
  }

  test("a claim takes the provider id attached, which a callback then matches") {
    val (id, p) = (unique("m"), unique("p"))
    for {
      l <- log
      _ <- l.claim(record(id, None))
      attached <- l.attach(mid(id), pid(p))
      applied <- l.report(Channel.Sms, event(p, DeliveryState.Delivered), at)
    } yield {
      assertEquals(attached.provider, Some(pid(p)))
      assert(applied.isInstanceOf[Reported.Applied], applied.toString)
    }
  }

  test("a released claim leaves no record and can be claimed again") {
    val id = unique("m")
    for {
      l <- log
      _ <- l.claim(record(id, None))
      _ <- l.release(mid(id))
      gone <- l.message(mid(id))
      again <- l.claim(record(id, None))
    } yield {
      assertEquals(gone, None)
      assertEquals(again, None)
    }
  }

  test("racing claims of one message are won once") {
    val id = unique("m")
    for {
      l <- log
      results <- List.fill(8)(()).parTraverse(_ => l.claim(record(id, None)))
    } yield assertEquals(results.count(_.isEmpty), 1)
  }

  test("attaching to a message never claimed fails") {
    log.flatMap(_.attach(mid(unique("none")), pid(unique("p"))).attempt).map(r => assert(r.isLeft, r.toString))
  }

  test("a callback moves a message up and a later sent never overwrites delivered") {
    val (id, p) = (unique("m"), unique("p"))
    for {
      l <- log
      _ <- l.sent(record(id, Some(p)))
      delivered <- l.report(Channel.Sms, event(p, DeliveryState.Delivered, Some(at.plusSeconds(5))), at.plusSeconds(9))
      late <- l.report(Channel.Sms, event(p, DeliveryState.Sent), at.plusSeconds(20))
      read <- l.message(mid(id))
    } yield {
      assert(delivered.isInstanceOf[Reported.Applied], delivered.toString)
      assert(late.isInstanceOf[Reported.Unchanged], late.toString)
      assertEquals(read.map(r => (r.state, r.updatedAt)), Some((DeliveryState.Delivered, at.plusSeconds(5))))
    }
  }

  test("the same callback twice changes nothing the second time") {
    val (id, p) = (unique("m"), unique("p"))
    for {
      l <- log
      _ <- l.sent(record(id, Some(p)))
      first <- l.report(Channel.Sms, event(p, DeliveryState.Bounced, None, Some("unreachable")), at.plusSeconds(3))
      second <- l.report(Channel.Sms, event(p, DeliveryState.Bounced, None, Some("unreachable")), at.plusSeconds(30))
      read <- l.message(mid(id))
    } yield {
      assert(first.isInstanceOf[Reported.Applied], first.toString)
      assert(second.isInstanceOf[Reported.Unchanged], second.toString)
      assertEquals(read.map(r => (r.state, r.reason, r.updatedAt)), Some((DeliveryState.Bounced, Some("unreachable"), at.plusSeconds(3))))
    }
  }

  test("opened moves past delivered, and a bounce after delivered or opened is ignored") {
    val (id, p) = (unique("m"), unique("p"))
    for {
      l <- log
      _ <- l.sent(record(id, Some(p)))
      _ <- l.report(Channel.Sms, event(p, DeliveryState.Delivered), at)
      opened <- l.report(Channel.Sms, event(p, DeliveryState.Opened), at)
      bounced <- l.report(Channel.Sms, event(p, DeliveryState.Bounced), at)
      read <- l.message(mid(id))
    } yield {
      assert(opened.isInstanceOf[Reported.Applied])
      assert(bounced.isInstanceOf[Reported.Unchanged])
      assertEquals(read.map(_.state), Some(DeliveryState.Opened))
    }
  }

  test("a callback for a provider id the log never saw is unmatched, also on another channel") {
    val (id, p) = (unique("m"), unique("p"))
    for {
      l <- log
      _ <- l.sent(record(id, Some(p)))
      none <- l.report(Channel.Sms, event(unique("ghost"), DeliveryState.Delivered), at)
      other <- l.report(Channel.Telegram, event(p, DeliveryState.Delivered), at)
      read <- l.message(mid(id))
    } yield {
      assertEquals(none, Reported.Unmatched)
      assertEquals(other, Reported.Unmatched)
      assertEquals(read.map(_.state), Some(DeliveryState.Sent))
    }
  }

  test("a message sent without a provider id is never matched by a callback") {
    for {
      l <- log
      _ <- l.sent(record(unique("m"), None))
      none <- l.report(Channel.Sms, event(unique("p"), DeliveryState.Delivered), at)
    } yield assertEquals(none, Reported.Unmatched)
  }

  test("messages are listed per recipient and channel, the latest first") {
    val to = unique("+1").replace("-", "")
    val (a, b, c, d) = (unique("a"), unique("b"), unique("c"), unique("d"))
    for {
      l <- log
      _ <- l.sent(record(a, None, to, sentAt = at))
      _ <- l.sent(record(b, None, to, sentAt = at.plusSeconds(10)))
      _ <- l.sent(record(c, None, to, Channel.Telegram, at.plusSeconds(20)))
      _ <- l.sent(record(d, None, "+999", sentAt = at.plusSeconds(30)))
      listed <- l.recipient(Channel.Sms, to)
      others <- l.recipient(Channel.Slack, to)
    } yield {
      assertEquals(listed.map(_.message.value), List(b, a))
      assertEquals(others, Nil)
    }
  }

  test("two racing callbacks leave the higher state") {
    val (id, p) = (unique("m"), unique("p"))
    for {
      l <- log
      _ <- l.sent(record(id, Some(p)))
      _ <- List(DeliveryState.Sent, DeliveryState.Delivered, DeliveryState.Opened, DeliveryState.Sent, DeliveryState.Delivered)
        .parTraverse(s => l.report(Channel.Sms, event(p, s), at))
      read <- l.message(mid(id))
    } yield assertEquals(read.map(_.state), Some(DeliveryState.Opened))
  }

  test("times finer than the store holds are accepted in a record and in a callback") {
    val (id, p) = (unique("m"), unique("p"))
    val fine = Instant.parse("2027-03-01T10:00:00.123456789Z")
    for {
      l <- log
      _ <- l.sent(record(id, Some(p), sentAt = fine))
      applied <- l.report(Channel.Sms, event(p, DeliveryState.Delivered, Some(fine.plusNanos(7))), fine.plusNanos(9))
      read <- l.message(mid(id))
    } yield {
      assert(applied.isInstanceOf[Reported.Applied], applied.toString)
      assertEquals(read.map(_.state), Some(DeliveryState.Delivered))
      assert(read.exists(r => java.time.Duration.between(r.updatedAt, fine).abs.toNanos < 1000L), read.toString)
    }
  }

  test("a channel no module knows is stored and read back by name") {
    val to = unique("x")
    val carrier = Channel.named("Carrier").fold(sys.error, identity)
    for {
      l <- log
      _ <- l.sent(record(unique("m"), None, to, carrier))
      listed <- l.recipient(carrier, to)
    } yield assertEquals(listed.map(_.channel), List(carrier))
  }
}
