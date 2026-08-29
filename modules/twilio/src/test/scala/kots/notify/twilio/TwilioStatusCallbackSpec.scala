package kots.notify.twilio

import cats.effect.IO
import kots.notify._
import kots.notify.mem.MemDeliveryLog
import munit.CatsEffectSuite

import java.time.Instant

/** The status callback of the messages API: signature and states. */
class TwilioStatusCallbackSpec extends CatsEffectSuite {

  private val url = "https://example.test/hooks/twilio/status"
  private val form = "MessageSid=SM123&MessageStatus=delivered&To=%2B34600000000&From=%2B441234000000&AccountSid=AC1"
  private val independent = "pVedaLvX0R0qdsce0bx0DEekO7A="

  private val at = Instant.parse("2027-03-01T10:00:00Z")

  private def fields(body: String) = TwilioStatusCallback.fields(body).fold(fail(_), identity)

  test("a signature made by an independent implementation is accepted") {
    assert(TwilioStatusCallback.authentic("token1", url, fields(form), independent))
  }

  test("the documented example signature of the provider is accepted") {
    val params = List("Digits" -> "1234", "To" -> "+18005551212", "From" -> "+14158675310", "Caller" -> "+14158675310", "CallSid" -> "CA1234567890ABCDE")
    assert(TwilioStatusCallback.authentic("12345", "https://mycompany.com/myapp.php?foo=1&bar=2", params, "GvWf1cFY/Q7PnoempGyD5oXAezc="))
  }

  test("a changed field, url, token or signature is refused") {
    assert(!TwilioStatusCallback.authentic("token1", url, fields(form.replace("delivered", "failed")), independent))
    assert(!TwilioStatusCallback.authentic("token1", url + "/", fields(form), independent))
    assert(!TwilioStatusCallback.authentic("token2", url, fields(form), independent))
    assert(!TwilioStatusCallback.authentic("", url, fields(form), independent))
    assert(!TwilioStatusCallback.authentic("token1", url, fields(form), ""))
    assert(!TwilioStatusCallback.authentic("token1", url, fields(form) :+ ("Extra" -> "1"), independent))
  }

  test("form fields are read decoded, in order, and a bad escape is refused") {
    assertEquals(TwilioStatusCallback.fields("a=%2B1&b=x+y&c&&d="), Right(List("a" -> "+1", "b" -> "x y", "c" -> "", "d" -> "")))
    assert(TwilioStatusCallback.fields("a=%zz").isLeft)
  }

  private def status(name: String, more: String = "") = fields(s"MessageSid=SM9&MessageStatus=$name$more")

  test("statuses map to states, and the in-flight ones are not state changes") {
    val states = List("sent", "delivered", "read", "undelivered", "failed").map(s => TwilioStatusCallback.event(status(s)).map(_.map(_.state)))
    assertEquals(states, List(Right(Some(DeliveryState.Sent)), Right(Some(DeliveryState.Delivered)), Right(Some(DeliveryState.Opened)), Right(Some(DeliveryState.Bounced)), Right(Some(DeliveryState.Bounced))))
    List("queued", "accepted", "scheduled", "sending", "canceled").foreach(s => assertEquals(TwilioStatusCallback.event(status(s)), Right(None)))
  }

  test("a failure carries the error code and the legacy field names are read") {
    assertEquals(TwilioStatusCallback.event(status("undelivered", "&ErrorCode=30003")).map(_.flatMap(_.reason)), Right(Some("twilio error 30003")))
    assertEquals(TwilioStatusCallback.event(fields("SmsSid=SM1&SmsStatus=delivered")).map(_.map(_.provider.value)), Right(Some("SM1")))
  }

  test("a callback without sid or status, or with an unknown status, is malformed") {
    assert(TwilioStatusCallback.event(fields("MessageStatus=sent")).isLeft)
    assert(TwilioStatusCallback.event(fields("MessageSid=SM1")).isLeft)
    assert(TwilioStatusCallback.event(status("exploded")).isLeft)
  }

  private def logged =
    MemDeliveryLog.create[IO].flatMap { log =>
      val record = DeliveryRecord(MessageId.parse("m1").toOption.get, Channel.Sms, "+34600000000", ProviderMessageId.parse("SM123").toOption, DeliveryState.Sent, None, at, at)
      log.sent(record).as(log)
    }

  test("a signed bounce callback marks the message bounced with its reason, and a duplicate changes nothing") {
    val body = "MessageSid=SM123&MessageStatus=undelivered&ErrorCode=30005"
    val signature = {
      val signed = url + fields(body).sorted.map { case (n, v) => n + v }.mkString
      java.util.Base64.getEncoder.encodeToString(Hmac.sha1("token1".getBytes, signed.getBytes))
    }
    logged.flatMap { log =>
      for {
        first <- TwilioStatusCallback.record[IO](log, "token1", url, body, signature, at.plusSeconds(5))
        second <- TwilioStatusCallback.record[IO](log, "token1", url, body, signature, at.plusSeconds(50))
        read <- log.message(MessageId.parse("m1").toOption.get)
      } yield {
        assert(first.asInstanceOf[CallbackOutcome.Recorded].results.head.isInstanceOf[Reported.Applied], first.toString)
        assert(second.asInstanceOf[CallbackOutcome.Recorded].results.head.isInstanceOf[Reported.Unchanged], second.toString)
        assertEquals(read.map(r => (r.state, r.reason, r.updatedAt)), Some((DeliveryState.Bounced, Some("twilio error 30005"), at.plusSeconds(5))))
      }
    }
  }

  test("a forged, malformed or in-flight callback never changes the log") {
    logged.flatMap { log =>
      val signedFor = (body: String) => {
        val signed = url + fields(body).sorted.map { case (n, v) => n + v }.mkString
        java.util.Base64.getEncoder.encodeToString(Hmac.sha1("token1".getBytes, signed.getBytes))
      }
      for {
        forged <- TwilioStatusCallback.record[IO](log, "token1", url, form, "AAAA", at)
        garbled <- TwilioStatusCallback.record[IO](log, "token1", url, "a=%zz", "AAAA", at)
        unknown <- TwilioStatusCallback.record[IO](log, "token1", url, "MessageSid=SM123&MessageStatus=exploded", signedFor("MessageSid=SM123&MessageStatus=exploded"), at)
        queued <- TwilioStatusCallback.record[IO](log, "token1", url, "MessageSid=SM123&MessageStatus=queued", signedFor("MessageSid=SM123&MessageStatus=queued"), at)
        read <- log.message(MessageId.parse("m1").toOption.get)
      } yield {
        assertEquals(forged, CallbackOutcome.Forged)
        assert(garbled.isInstanceOf[CallbackOutcome.Malformed])
        assert(unknown.isInstanceOf[CallbackOutcome.Malformed])
        assertEquals(queued, CallbackOutcome.Recorded(Nil))
        assertEquals(read.map(_.state), Some(DeliveryState.Sent))
      }
    }
  }
}
