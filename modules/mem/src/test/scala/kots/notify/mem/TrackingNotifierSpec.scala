package kots.notify.mem

import cats.effect.IO
import cats.syntax.all._
import kots.notify._
import munit.CatsEffectSuite

import java.util.concurrent.atomic.AtomicInteger

/** A message is sent once and logged as sent with the provider's name for it. */
class TrackingNotifierSpec extends CatsEffectSuite {

  private final class Counting(val channel: Channel, answer: Submission) extends TrackedPlugin[IO] {
    val calls = new AtomicInteger(0)
    def submit(recipient: Recipient, message: RenderedMessage): IO[Submission] = IO { calls.incrementAndGet(); answer }.flatTap(_ => IO.sleep(scala.concurrent.duration.DurationInt(30).millis))
    def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] = submit(recipient, message).map(Submission.outcome)
  }

  private final class Plain(val channel: Channel, answer: DeliveryOutcome) extends NotificationPlugin[IO] {
    def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] = IO.pure(answer)
  }

  private val render: (Channel, String) => Either[String, RenderedMessage] =
    (_, text) => if (text.isEmpty) Left("empty") else Right(RenderedMessage("", text))

  private def id(raw: String) = MessageId.parse(raw).fold(sys.error, identity)
  private val to = Recipient.sms("+34600000000").fold(sys.error, identity)
  private val provider = ProviderMessageId.parse("SM1").toOption

  private def notifier(plugins: NotificationPlugin[IO]*) =
    MemDeliveryLog.create[IO].map { log =>
      (new TrackingNotifier[IO, String](NotificationPlugins.of(plugins), render, log), log)
    }

  test("an accepted message is logged as sent with the provider's id") {
    val plugin = new Counting(Channel.Sms, Submission.Accepted(provider))
    notifier(plugin).flatMap { case (n, log) =>
      n.notify(id("m1"), to, "hi").flatMap(sent => log.message(id("m1")).map { read =>
        assertEquals(sent.map(r => (r.state, r.provider, r.recipient, r.channel)), Right((DeliveryState.Sent, provider, "+34600000000", Channel.Sms)))
        assertEquals(read, sent.toOption)
      })
    }
  }

  test("the same message id is sent once and answers its record again") {
    val plugin = new Counting(Channel.Sms, Submission.Accepted(provider))
    notifier(plugin).flatMap { case (n, _) =>
      for {
        first <- n.notify(id("m1"), to, "hi")
        again <- n.notify(id("m1"), to, "hi")
      } yield {
        assertEquals(again, first)
        assertEquals(plugin.calls.get, 1)
      }
    }
  }

  test("two concurrent calls with one id send once and both answer a record") {
    val plugin = new Counting(Channel.Sms, Submission.Accepted(provider))
    notifier(plugin).flatMap { case (n, _) =>
      List.fill(5)(()).parTraverse(_ => n.notify(id("m1"), to, "hi")).map { answers =>
        assertEquals(plugin.calls.get, 1)
        assert(answers.forall(_.isRight), answers.toString)
      }
    }
  }

  test("the message is claimed in the log before the plugin is asked to send it") {
    MemDeliveryLog.create[IO].flatMap { log =>
      val seen = new java.util.concurrent.atomic.AtomicReference[Option[DeliveryRecord]](None)
      val plugin = new TrackedPlugin[IO] {
        val channel = Channel.Sms
        def submit(recipient: Recipient, message: RenderedMessage): IO[Submission] =
          log.message(id("m1")).map { held => seen.set(held); Submission.Accepted(provider) }
        def send(recipient: Recipient, message: RenderedMessage): IO[DeliveryOutcome] = submit(recipient, message).map(Submission.outcome)
      }
      new TrackingNotifier[IO, String](NotificationPlugins.of(Seq(plugin)), render, log).notify(id("m1"), to, "hi").map { _ =>
        assert(seen.get.isDefined)
      }
    }
  }

  test("a refused send frees the claim so the message can be sent again") {
    val plugin = new Counting(Channel.Sms, Submission.Rejected("later", RefusalKind.Remote))
    notifier(plugin).flatMap { case (n, log) =>
      for {
        _ <- n.notify(id("m1"), to, "hi")
        held <- log.message(id("m1"))
        _ <- n.notify(id("m1"), to, "hi")
      } yield {
        assertEquals(held, None)
        assertEquals(plugin.calls.get, 2)
      }
    }
  }

  test("a plain plugin is logged as sent without a provider id") {
    notifier(new Plain(Channel.Sms, DeliveryOutcome.Delivered)).flatMap { case (n, _) =>
      n.notify(id("m1"), to, "hi").map(r => assertEquals(r.map(_.provider), Right(None)))
    }
  }

  test("a refusal is not logged") {
    notifier(new Plain(Channel.Sms, DeliveryOutcome.Refused("no", RefusalKind.Unreachable))).flatMap { case (n, log) =>
      for {
        out <- n.notify(id("m1"), to, "hi")
        read <- log.message(id("m1"))
      } yield {
        assertEquals(out, Left(NotificationRefusal.Undelivered(Channel.Sms, "no", RefusalKind.Unreachable)))
        assertEquals(read, None)
      }
    }
  }

  test("a rejected submission is a refusal and a missing plugin or wording is named") {
    notifier(new Counting(Channel.Sms, Submission.Rejected("bad number", RefusalKind.Recipient))).flatMap { case (n, _) =>
      for {
        rejected <- n.notify(id("m1"), to, "hi")
        none <- n.notify(id("m2"), Recipient.slack("#a").fold(sys.error, identity), "hi")
        unworded <- n.notify(id("m3"), to, "")
      } yield {
        assertEquals(rejected, Left(NotificationRefusal.Undelivered(Channel.Sms, "bad number", RefusalKind.Recipient)))
        assertEquals(Submission.outcome(Submission.Rejected("busy", RefusalKind.Remote)), DeliveryOutcome.Refused("busy", RefusalKind.Remote))
        assertEquals(none, Left(NotificationRefusal.NoPluginFor(Channel.Slack)))
        assertEquals(unworded, Left(NotificationRefusal.Unrenderable(Channel.Sms, "empty")))
      }
    }
  }

  test("wording from templates and a callback that arrives after the send") {
    val key = TemplateKey.parse("bare").fold(sys.error, identity)
    val plugin = new Counting(Channel.Sms, Submission.Accepted(provider))
    MemDeliveryLog.create[IO].flatMap { log =>
      val n = TrackingNotifier.templated[IO, Spoken, Spoken](NotificationPlugins.of(Seq(plugin)), Spoken.templates, log)(l => TemplateCall(key, l, Map.empty))
      for {
        sent <- n.notify(id("m1"), to, Spoken.EsMx)
        reported <- log.report(Channel.Sms, DeliveryEvent(provider.get, DeliveryState.Delivered, None, None), java.time.Instant.EPOCH)
        missing <- n.notify(id("m2"), to, Spoken.Fr)
      } yield {
        assertEquals(sent.map(_.state), Right(DeliveryState.Sent))
        assert(reported.isInstanceOf[Reported.Applied], reported.toString)
        assert(missing.left.exists(_.isInstanceOf[NotificationRefusal.Unrenderable]), missing.toString)
      }
    }
  }
}
