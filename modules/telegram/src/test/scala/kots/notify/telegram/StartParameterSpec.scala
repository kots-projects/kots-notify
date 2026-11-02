package kots.notify.telegram

import munit.FunSuite

class StartParameterSpec extends FunSuite {

  import StartParameter.Refusal

  private def read(raw: String) = StartParameter.parse(raw).map(_.value)

  test("every character of the documented grammar is taken, up to 64 of them") {
    val all = ('A' to 'Z').mkString + ('a' to 'z').mkString + ('0' to '9').mkString + "_-"
    assertEquals(read(all), Right(all))
    assertEquals(read("a"), Right("a"))
    assertEquals(read("-"), Right("-"))
    assertEquals(read("Z" * 64), Right("Z" * 64))
  }

  test("an empty text is refused as empty and 65 characters as too long") {
    assertEquals(read(""), Left(Refusal.Empty))
    assertEquals(read("a" * 65), Left(Refusal.TooLong))
    assertEquals(read("/" * 65), Left(Refusal.TooLong))
  }

  test("a character next to an allowed range or outside ASCII is illegal") {
    List("@", "[", "`", "{", "/", ":", ",", ".", "^", "a b", " a", "a ", "a\tb", "a\nb", "a\u0000", "a+b", "a=b", "a/b", "a%20", "é", "１２", "а", "a\uD83D\uDE00").foreach { raw =>
      assertEquals(read(raw), Left(Refusal.Illegal), raw)
    }
  }

  test("a parameter shown as text does not carry its value") {
    val shown = StartParameter.parse("secret-link-token").fold(refusal => fail(refusal.toString), _.toString)
    assert(!shown.contains("secret-link-token"), shown)
  }

  test("a text far over the bound is refused without a scan") {
    val far = "a" * 40000000
    val began = System.nanoTime()
    val answer = read(far)
    val spent = (System.nanoTime() - began) / 1000000
    assertEquals(answer, Left(Refusal.TooLong))
    assert(spent < 1000, s"$spent ms")
  }
}
