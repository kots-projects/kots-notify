package kots.notify.smtp

import munit.FunSuite

/** What a server offers after EHLO, and the steps of each login. */
class SmtpExtensionsSpec extends FunSuite {

  test("PLAIN is preferred, LOGIN taken when it is all there is, and none is no mechanism") {
    assertEquals(SmtpExtensions(List("SIZE 100", "AUTH LOGIN PLAIN")).mechanism, Some(SmtpMechanism.Plain))
    assertEquals(SmtpExtensions(List("AUTH=LOGIN")).mechanism, Some(SmtpMechanism.Login))
    assertEquals(SmtpExtensions(List("AUTH CRAM-MD5")).mechanism, None)
    assertEquals(SmtpExtensions(List("8BITMIME")).mechanism, None)
  }

  test("STARTTLS is offered only when the server names it") {
    assert(SmtpExtensions.of(SmtpReply(250, List("mail.example.test", "starttls"))).startTls)
    assert(!SmtpExtensions.of(SmtpReply(250, List("mail.example.test", "8BITMIME"))).startTls)
  }

  test("LOGIN presents the user and the password in turn, each answered by its code") {
    val steps = SmtpMechanism.Login.exchange(SmtpCredentials("ada", "secret")).toList
    assertEquals(steps.map(_.expected), List(SmtpCode.Challenge, SmtpCode.Challenge, SmtpCode.Authenticated))
    assertEquals(steps.map(_.command).tail, List("YWRh", "c2VjcmV0"))
  }

  test("a step never prints what it presents") {
    assert(!SmtpMechanism.Plain.exchange(SmtpCredentials("ada", "secret")).head.toString.contains("AGFkYQBzZWNyZXQ="))
  }
}
