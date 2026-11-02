package kots.notify.telegram

import munit.FunSuite

class SecretTokenSpec extends FunSuite {

  import SecretToken.Refusal

  private val text = "bot-webhook-secret-0123456789"

  private val secret = SecretToken.parse(text).fold(fail(_), identity)

  test("the header the provider sends is named as documented") {
    assertEquals(SecretToken.Header, "X-Telegram-Bot-Api-Secret-Token")
  }

  test("the configured secret in the header is accepted") {
    assertEquals(secret.check(Some(text)), Right(()))
    val longest = "a" * 256
    assertEquals(SecretToken.parse(longest).flatMap(_.check(Some(longest))), Right(()))
    assertEquals(SecretToken.parse("-").flatMap(_.check(Some("-"))), Right(()))
  }

  test("an absent, empty, over-long or wrong header is refused by its cause") {
    assertEquals(secret.check(None), Left(Refusal.Absent))
    assertEquals(secret.check(Some("")), Left(Refusal.Empty))
    assertEquals(secret.check(Some("a" * 257)), Left(Refusal.TooLong))
    assertEquals(secret.check(Some("a" * 256)), Left(Refusal.Wrong))
    List("another-secret-0123456789", text + "0", text.dropRight(1), text.toUpperCase, " " + text, text + " ", text.replace('0', 'O'), "x", text + "\u0000").foreach { header =>
      assertEquals(secret.check(Some(header)), Left(Refusal.Wrong), header)
    }
  }

  test("the over-long refusal does not depend on the secret, so no compare ran") {
    assertEquals(SecretToken.parse("a" * 256).flatMap(_.check(Some("a" * 257)).left.map(_.toString)), Left("TooLong"))
  }

  test("a secret is 1 to 256 characters of the documented grammar") {
    val all = ('A' to 'Z').mkString + ('a' to 'z').mkString + ('0' to '9').mkString + "_-"
    assert(SecretToken.parse(all).isRight)
    assert(SecretToken.parse("a").isRight)
    assert(SecretToken.parse("a" * 256).isRight)
    List("", "a" * 257, "a b", "a.b", "a/b", "é", "a\n", "@", "[", "`", "{", "/", ":").foreach(raw => assert(SecretToken.parse(raw).isLeft, raw))
  }

  test("no text made from a secret, a refusal or a refused secret carries it") {
    val hidden = "hidden-secret-77"
    val bad = "hidden secret 77"
    val shown = List(
      SecretToken.parse(hidden).toString,
      SecretToken.parse(hidden).map(_.check(Some("wrong"))).toString,
      SecretToken.parse(hidden).map(_.check(Some(hidden + hidden))).toString,
      SecretToken.parse(bad).toString,
      SecretToken.parse(hidden * 20).toString,
    )
    shown.foreach(one => assert(!one.contains("hidden"), one))
    assertEquals(SecretToken.parse(hidden).map(_.toString), Right("SecretToken(***)"))
  }

  test("a header far over the bound is refused without a compare") {
    val far = Some("a" * 40000000)
    val began = System.nanoTime()
    val answer = secret.check(far)
    val spent = (System.nanoTime() - began) / 1000000
    assertEquals(answer, Left(Refusal.TooLong))
    assert(spent < 1000, s"$spent ms")
  }
}
