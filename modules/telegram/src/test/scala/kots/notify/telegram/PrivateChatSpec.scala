package kots.notify.telegram

import munit.FunSuite

class PrivateChatSpec extends FunSuite {

  test("a positive id under 2^52 is the chat of one person") {
    assertEquals(PrivateChat.of(1L).map(_.id), Some(1L))
    assertEquals(PrivateChat.of(555001L).map(_.address), Some("555001"))
    assertEquals(PrivateChat.of(4503599627370495L).map(_.id), Some(4503599627370495L))
    assertEquals(PrivateChat.of(555001L).map(_.toString), Some("555001"))
  }

  test("zero, a group id and an id of 2^52 or more are no private chat") {
    List(0L, -1L, -4123456L, -1001234567890L, 4503599627370496L, Long.MaxValue, Long.MinValue).foreach(id => assertEquals(PrivateChat.of(id), None, id.toString))
  }
}
