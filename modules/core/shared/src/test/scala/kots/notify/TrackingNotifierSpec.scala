package kots.notify

import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all._
import munit.CatsEffectSuite

import java.time.Instant

/** The tracking notifier over a log the test holds, on every platform. */
class TrackingNotifierSpec extends CatsEffectSuite {

  private final class HeldLog(held: Ref[IO, Map[MessageId, DeliveryRecord]]) extends DeliveryLog[IO] {
    def sent(record: DeliveryRecord): IO[DeliveryRecord] = IO.pure(record)
    def claim(record: DeliveryRecord): IO[Option[DeliveryRecord]] =
      held.modify(kept => kept.get(record.message).fold((kept.updated(record.message, record), Option.empty[DeliveryRecord]))(known => (kept, Some(known))))
    def attach(id: MessageId, provider: ProviderMessageId): IO[DeliveryRecord] =
      held.updateAndGet(_.updatedWith(id)(_.map(_.copy(provider = Some(provider))))).map(_(id))
    def release(id: MessageId): IO[Unit] = held.update(_ - id)
    def report(channel: Channel, event: DeliveryEvent, received: Instant): IO[Reported] = IO.pure(Reported.Unmatched)
    def message(id: MessageId): IO[Option[DeliveryRecord]] = held.get.map(_.get(id))
    def recipient(channel: Channel, address: String): IO[List[DeliveryRecord]] = IO.pure(Nil)
  }

  private final class Tracked(answer: Submission) extends TrackedPlugin[IO] {
    def channel: Channel = Channel.Sms
    def submit(recipient: Recipient, message: RenderedMessage): IO[Submission] = IO.pure(answer)
    def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] = submit(recipient, message).map(Submission.outcome)
  }

  private final class Plain(answer: DeliveryOutcome) extends NotificationPlugin[IO] {
    def channel: Channel = Channel.Sms
    def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] = IO.pure(answer)
  }

  private val render: (Channel, String) => Either[String, RenderedMessage] =
    (_, text) => if (text.isEmpty) Left("empty") else Right(RenderedMessage("", text))

  private val id = MessageId.parse("m1").fold(sys.error, identity)
  private val to = Recipient.sms("+34600000000").fold(sys.error, identity)
  private val provider = ProviderMessageId.parse("SM1").toOption

  private def told(plugins: NotificationPlugin[IO]*)(recipient: Recipient, text: String): IO[(Either[NotificationRefusal, DeliveryRecord], Option[DeliveryRecord])] =
    Ref.of[IO, Map[MessageId, DeliveryRecord]](Map.empty).map(new HeldLog(_)).flatMap { log =>
      new TrackingNotifier[IO, String](NotificationPlugins.of(plugins), render, log).notify(id, recipient, text).product(log.message(id))
    }

  test("a plain plugin's refusal keeps its reason and kind, and frees the claim") {
    told(new Plain(DeliveryOutcome.Refused("no route", RefusalKind.Unreachable)))(to, "hi").map { case (out, held) =>
      assertEquals(out, Left(NotificationRefusal.Undelivered(Channel.Sms, "no route", RefusalKind.Unreachable)))
      assertEquals(held, None)
    }
  }

  test("a tracked plugin's rejection keeps its reason and kind, and frees the claim") {
    val rejected = Submission.Rejected("bad number", RefusalKind.Recipient)
    told(new Tracked(rejected))(to, "hi").map { case (out, held) =>
      assertEquals(out, Left(NotificationRefusal.Undelivered(Channel.Sms, "bad number", RefusalKind.Recipient)))
      assertEquals(held, None)
      assertEquals(Submission.outcome(rejected), DeliveryOutcome.Refused("bad number", RefusalKind.Recipient))
    }
  }

  test("an accepted message is held as sent, with the provider's id when it gives one") {
    (told(new Tracked(Submission.Accepted(provider)))(to, "hi"), told(new Plain(DeliveryOutcome.Delivered))(to, "hi")).mapN { (tracked, plain) =>
      assertEquals(tracked._1.map(record => (record.state, record.provider)), Right((DeliveryState.Sent, provider)))
      assertEquals(tracked._2, tracked._1.toOption)
      assertEquals(plain._1.map(_.provider), Right(None))
      assertEquals(Submission.outcome(Submission.Accepted(provider)), DeliveryOutcome.Delivered)
    }
  }

  test("a message already held is answered from the log, and nothing is sent") {
    Ref.of[IO, Map[MessageId, DeliveryRecord]](Map.empty).map(new HeldLog(_)).flatMap { log =>
      val first = new TrackingNotifier[IO, String](NotificationPlugins.of(Seq(new Plain(DeliveryOutcome.Delivered))), render, log)
      val second = new TrackingNotifier[IO, String](NotificationPlugins.of(Seq(new Plain(DeliveryOutcome.Refused("down", RefusalKind.Remote)))), render, log)
      (first.notify(id, to, "hi"), second.notify(id, to, "hi")).mapN((sent, again) => assertEquals(again, sent))
    }
  }

  test("a channel without a plugin and a message without words are named, and nothing is held") {
    val slack = Recipient.slack("#a").fold(sys.error, identity)
    (told(new Plain(DeliveryOutcome.Delivered))(slack, "hi"), told(new Plain(DeliveryOutcome.Delivered))(to, "")).mapN { (none, unworded) =>
      assertEquals(none, (Left(NotificationRefusal.NoPluginFor(Channel.Slack)): Either[NotificationRefusal, DeliveryRecord], Option.empty[DeliveryRecord]))
      assertEquals(unworded, (Left(NotificationRefusal.Unrenderable(Channel.Sms, "empty")): Either[NotificationRefusal, DeliveryRecord], Option.empty[DeliveryRecord]))
    }
  }

  test("wording from templates reaches the plugin, and a missing wording is named") {
    val key = TemplateKey.parse("bare").fold(sys.error, identity)
    Ref.of[IO, Map[MessageId, DeliveryRecord]](Map.empty).map(new HeldLog(_)).flatMap { log =>
      val worded = TrackingNotifier.templated[IO, Spoken, Spoken](NotificationPlugins.of(Seq(new Plain(DeliveryOutcome.Delivered))), Spoken.templates, log)(TemplateCall(key, _, Map.empty))
      (worded.notify(id, to, Spoken.EsMx), worded.notify(MessageId.parse("m2").fold(sys.error, identity), to, Spoken.Fr)).mapN { (sent, missing) =>
        assertEquals(sent.map(_.state), Right(DeliveryState.Sent))
        assert(missing.left.exists(_.isInstanceOf[NotificationRefusal.Unrenderable]), missing.toString)
      }
    }
  }
}
