package kots.notify.data

import cats.effect.IO
import kots.notify._

import java.time.Instant
import scala.concurrent.duration._

/** The delivery log contract against a live PostgreSQL, then what only the database can show. */
class DataDeliveryLogSpec extends DeliveryLogContract {

  override def munitIOTimeout: Duration = 2.minutes

  private val postgres = new TestPostgres()

  override def beforeAll(): Unit = postgres.start()

  override def afterAll(): Unit = postgres.stop()

  def log: IO[DeliveryLog[IO]] = IO.pure(new DataDeliveryLog[IO](postgres.owner))

  private val at = Instant.parse("2027-03-01T10:00:00Z")

  test("a table is named by a plain identifier only") {
    assert(DeliveryTable.of("delivery_log_2").isRight)
    List("", "Log", "a b", "a;drop table x", "1a", "x" * 42).foreach(raw => assert(DeliveryTable.of(raw).isLeft, raw))
  }

  test("a log over another table keeps its rows apart") {
    val other = DeliveryTable.of("other_log").fold(sys.error, identity)
    postgres.execute(other.schema)
    val record = DeliveryRecord(MessageId.parse(unique("m")).toOption.get, Channel.Sms, "+1", None, DeliveryState.Sent, None, at, at)
    for {
      kept <- new DataDeliveryLog[IO](postgres.owner, other).sent(record)
      here <- new DataDeliveryLog[IO](postgres.owner).message(record.message)
    } yield {
      assertEquals(kept, record)
      assertEquals(here, None)
    }
  }

  test("the database refuses a state outside the four and two messages with one provider id") {
    val id = unique("m")
    val attempt = scala.util.Try(postgres.execute(s"INSERT INTO delivery_log VALUES ('$id', 'Sms', '+1', NULL, 'lost', NULL, now(), now())"))
    assert(attempt.isFailure)
    postgres.execute(s"INSERT INTO delivery_log VALUES ('${id}a', 'Sms', '+1', 'P-$id', 'sent', NULL, now(), now())")
    assert(scala.util.Try(postgres.execute(s"INSERT INTO delivery_log VALUES ('${id}b', 'Sms', '+2', 'P-$id', 'sent', NULL, now(), now())")).isFailure)
    postgres.execute(s"INSERT INTO delivery_log VALUES ('${id}c', 'Slack', '+2', 'P-$id', 'sent', NULL, now(), now())")
  }

  test("a state written outside the library is read back and still only moves up") {
    val id = unique("m")
    postgres.execute(s"INSERT INTO delivery_log VALUES ('$id', 'Telegram', '42', 'P-$id', 'delivered', NULL, '2027-03-01T10:00:00Z', '2027-03-01T10:00:00Z')")
    for {
      l <- log
      read <- l.message(MessageId.parse(id).toOption.get)
      late <- l.report(Channel.Telegram, DeliveryEvent(ProviderMessageId.parse(s"P-$id").toOption.get, DeliveryState.Sent, None, None), at)
    } yield {
      assertEquals(read.map(r => (r.state, r.channel)), Some((DeliveryState.Delivered, Channel.Telegram)))
      assert(late.isInstanceOf[Reported.Unchanged], late.toString)
    }
  }
}
