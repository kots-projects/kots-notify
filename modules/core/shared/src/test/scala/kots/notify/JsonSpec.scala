package kots.notify

import munit.FunSuite

/** The JSON escapes a chat channel's payload needs, so both channels agree on them. */
class JsonSpec extends FunSuite {

  test("a body is carried as a JSON string value") {
    assertEquals(Json.text("plain"), "plain")
    assertEquals(Json.text("a \"b\""), "a \\\"b\\\"")
    assertEquals(Json.text("a\\b"), "a\\\\b")
    assertEquals(Json.text("one\ntwo\tthree\r"), "one\\ntwo\\tthree\\r")
  }

  test("control characters in a body are escaped rather than left raw in the json") {
    val controls = List(0, 1, 8, 9, 12, 31).map(_.toChar).mkString
    assertEquals(Json.text(controls), "\\u0000\\u0001\\b\\t\\f\\u001f")
    assertEquals(Json.text("\u007f"), "\u007f")
  }

  test("an identifier is carried as a JSON string value, with no newline escape") {
    assertEquals(Json.identifier("#bookings"), "#bookings")
    assertEquals(Json.identifier("a \"b\""), "a \\\"b\\\"")
    assertEquals(Json.identifier("a\\b"), "a\\\\b")
    assertEquals(Json.identifier("one\ntwo"), "one\ntwo")
  }
}