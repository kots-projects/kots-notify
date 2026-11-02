package kots.notify.twilio

import munit.FunSuite

class CallbackAddressSpec extends FunSuite {

  import CallbackAddress.Refusal

  private def read(raw: String) = CallbackAddress.parse(raw).map(_.value)

  test("an absolute https address is taken as it is written") {
    List("https://example.test/hooks/status", "https://example.test/Hooks/Status?Tenant=A", "https://example.test", "https://example.test:8443/a/b?c=d&e=f", "https://example.test/a%20b", "https://sub.example.test/", "https://192.0.2.7/x").foreach { raw =>
      assertEquals(read(raw), Right(raw), raw)
    }
    assertEquals(CallbackAddress.parse("https://example.test/s").map(_.toString), Right("https://example.test/s"))
  }

  test("an http address is refused as not https") {
    assertEquals(read("http://example.test/hooks/status"), Left(Refusal.NotHttps))
    assertEquals(read("http://user:pass@example.test/"), Left(Refusal.NotHttps))
  }

  test("an address that carries a user or password is refused") {
    assertEquals(read("https://user:pass@example.test/hooks"), Left(Refusal.Credentials))
    assertEquals(read("https://user@example.test/hooks"), Left(Refusal.Credentials))
  }

  test("a text that is no absolute address with a host and no fragment is refused") {
    List("", " ", "example.test/hooks", "/hooks/status", "//example.test/hooks", "https:///hooks", "https://", "https://exa mple.test/", "https://example.test/a b", "https://example.test/#top", "https://bad_host.test/", "ftp://example.test/", "HTTPS://example.test/", "mailto:a@example.test", "https://example.test/\n", "javascript:alert(1)").foreach { raw =>
      assertEquals(read(raw), Left(Refusal.NotAddress), raw)
    }
  }

  private def sized(length: Int): String = {
    val head = "https://example.test/"
    head + "a" * (length - head.length)
  }

  test("an address of 2048 characters is taken and one more is too long") {
    assertEquals(CallbackAddress.MaxLength, 2048)
    assertEquals(read(sized(2048)).map(_.length), Right(2048))
    assertEquals(read(sized(2049)), Left(Refusal.TooLong))
    assertEquals(read("x" * 2049), Left(Refusal.TooLong))
  }

  test("an address far over the bound is refused without a scan") {
    val far = sized(40000000)
    val began = System.nanoTime()
    val answer = read(far)
    val spent = (System.nanoTime() - began) / 1000000
    assertEquals(answer, Left(Refusal.TooLong))
    assert(spent < 1000, s"$spent ms")
  }
}
