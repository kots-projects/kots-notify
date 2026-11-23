package kots.notify.smtp

import cats.effect.IO
import munit.CatsEffectSuite

/** Replies read line by line, as a server sends them. */
class SmtpReplySpec extends CatsEffectSuite {

  private def read(lines: String*): IO[SmtpReply] =
    IO(lines.iterator).flatMap(held => SmtpReply.read(IO(held.nextOption())))

  test("a reply is read to its last line") {
    read("250-mail.example.test", "250-8BITMIME", "250 AUTH PLAIN LOGIN")
      .assertEquals(SmtpReply(250, List("mail.example.test", "8BITMIME", "AUTH PLAIN LOGIN")))
  }

  test("a reply of a bare code carries one empty line") {
    read("221").assertEquals(SmtpReply(221, List("")))
  }

  test("a line without a code is garbled, and a reply cut short is a closed connection") {
    read("hello").attempt.assertEquals(Left(SmtpFailure.Garbled("hello"))) *>
      read("250-more").attempt.assertEquals(Left(SmtpFailure.Closed))
  }

  test("a continuation or final line with another code is not part of the reply") {
    read("250-first", "251-other").attempt.assertEquals(Left(SmtpFailure.UnexpectedCode(250, "251-other"))) *>
      read("250-first", "250-more", "550 gone").attempt.assertEquals(Left(SmtpFailure.UnexpectedCode(250, "550 gone")))
  }

  test("a final line of the reply's own code is kept, even when bare") {
    read("250-first", "250").assertEquals(SmtpReply(250, List("first", ""))) *>
      read("250-first", "250 ok").assertEquals(SmtpReply(250, List("first", "ok")))
  }
}
