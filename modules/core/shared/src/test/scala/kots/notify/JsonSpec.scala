package kots.notify

import munit.FunSuite

/** The two JSON escapes a chat channel's payload needs, so both channels agree on them. */
class JsonSpec extends FunSuite {

  test("a body is carried as a JSON string value") {
    assertEquals(Json.text("plain"), "plain")
    assertEquals(Json.text("a \"b\""), "a \\\"b\\\"")
    assertEquals(Json.text("a\\b"), "a\\\\b")
    assertEquals(Json.text("one\ntwo\tthree\r"), "one\\ntwo\\tthree\\r")
  }

  test("an identifier is carried as a JSON string value, with no newline escape") {
    assertEquals(Json.identifier("#bookings"), "#bookings")
    assertEquals(Json.identifier("a \"b\""), "a \\\"b\\\"")
    assertEquals(Json.identifier("a\\b"), "a\\\\b")
    assertEquals(Json.identifier("one\ntwo"), "one\ntwo")
  }
}