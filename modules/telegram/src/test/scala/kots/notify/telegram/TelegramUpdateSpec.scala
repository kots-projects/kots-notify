package kots.notify.telegram

import munit.FunSuite

import scala.io.{Codec, Source}
import scala.util.Try

class TelegramUpdateSpec extends FunSuite {

  import TelegramUpdate._

  private def recorded(name: String): String = {
    val source = Source.fromResource(s"updates/$name.json")(Codec.UTF8)
    try source.mkString.trim
    finally source.close()
  }

  private def seen(answer: Either[Refusal, TelegramUpdate]): Either[Refusal, Any] =
    answer.map {
      case Start(chat, parameter) => (chat.id, parameter.value)
      case other                  => other
    }

  private def message(text: String, kind: String = "\"private\"", chat: String = "42"): String =
    s"""{"update_id":7,"message":{"message_id":1,"date":1790000000,"chat":{"id":$chat,"type":$kind},"text":${io.circe.Json.fromString(text).noSpaces}}}"""

  private def text(raw: String) = seen(read(message(raw)))

  test("a recorded start of a private chat carries the chat and the parameter") {
    assertEquals(seen(read(recorded("start-private"))), Right((1111111L, "airplane")))
    assertEquals(seen(read(recorded("start-mention"))), Right((1111111L, "spaceship")))
    assertEquals(seen(read(recorded("start-short"))), Right((555001L, "Ab3_-" * 8 + "xyz")))
  }

  test("every other recorded update is told apart and none is a start") {
    val expected = List[(String, TelegramUpdate)](
      "start-bare" -> BareStart,
      "start-group" -> GroupChat,
      "start-basic-group" -> GroupChat,
      "channel-message" -> ChannelChat,
      "command-other" -> OtherCommand,
      "text-plain" -> NotCommand,
      "photo" -> NotCommand,
      "edited-message" -> EditedMessage,
      "channel-post" -> ChannelPost,
      "edited-channel-post" -> ChannelPost,
      "callback-query" -> CallbackQuery,
      "my-chat-member" -> OtherKind,
    )
    expected.foreach { case (name, update) => assertEquals(read(recorded(name)), Right(update), name) }
  }

  test("the start command takes spaces or tabs around one parameter") {
    val token = "Ab3_-" * 8 + "xyz"
    List(s"/start $token", s"/start@your_bot $token ", s"/start \t $token\t ", s"/start\t$token", s"/start@abcde $token", s"/start@${"a" * 32} $token").foreach { raw =>
      assertEquals(text(raw), Right((42L, token)), raw)
    }
    assertEquals(text(s"/start ${"a" * 64}"), Right((42L, "a" * 64)))
  }

  test("a start with no parameter is a bare start") {
    List("/start", "/start ", "/start \t ", "/start@your_bot", "/start@your_bot  ").foreach(raw => assertEquals(text(raw), Right(BareStart), raw))
  }

  test("a start with a parameter outside the grammar is refused by its cause") {
    assertEquals(text(s"/start ${"a" * 65}"), Right(RefusedStart(StartParameter.Refusal.TooLong)))
    List("/start abc def", "/start a/b", "/start a\nb", "/start abc\n", "/start \nabc", "/start é", "/start a+b=").foreach { raw =>
      assertEquals(text(raw), Right(RefusedStart(StartParameter.Refusal.Illegal)), raw)
    }
  }

  test("any other command, or a start not followed by a space or tab, is another command") {
    val token = "abc"
    List(s"/stop $token", "/help", "/", "/startx abc", "/start-abc", "/start/abc", s"/start\n$token", s"/START $token", s"/Start $token", s"/start@abcd $token", s"/start@${"a" * 33} $token", s"/start@your-bot $token", s"/start@ $token", s"/start@your_bot@x $token", "/start\u00a0abc", "/starts").foreach { raw =>
      assertEquals(text(raw), Right(OtherCommand), raw)
    }
  }

  test("a text that does not begin with a slash is no command") {
    List("", " ", "hello", "start abc", " /start abc", "hello /start abc", "\n/start abc", "\\start abc").foreach(raw => assertEquals(text(raw), Right(NotCommand), raw))
    assertEquals(read("""{"update_id":7,"message":{"chat":{"id":42,"type":"private"},"text":5}}"""), Right(NotCommand))
    assertEquals(read("""{"update_id":7,"message":{"chat":{"id":42,"type":"private"},"text":null}}"""), Right(NotCommand))
  }

  test("only a private chat with the id of one person starts the bot") {
    assertEquals(read(message("/start abc", "\"group\"")), Right(GroupChat))
    assertEquals(read(message("/start abc", "\"supergroup\"", "-1001234567890")), Right(GroupChat))
    assertEquals(read(message("/start abc", "\"channel\"", "-1001234567890")), Right(ChannelChat))
    List("\"Private\"", "\"\"", "\"secret\"", "5", "null", "[\"private\"]").foreach(kind => assertEquals(read(message("/start abc", kind)), Right(UnknownChat), kind))
    List("0", "-42", "4503599627370496", "\"42\"", "null", "42.5", "42.0", "4.2e1", "1e400", "[42]", "99999999999999999999999999").foreach { chat =>
      assertEquals(read(message("/start abc", chat = chat)), Right(UnknownChat), chat)
    }
    assertEquals(seen(read(message("/start abc", chat = "4503599627370495"))), Right((4503599627370495L, "abc")))
    List("""{"update_id":7,"message":{"text":"/start abc"}}""", """{"update_id":7,"message":{"chat":{"type":"private"},"text":"/start abc"}}""", """{"update_id":7,"message":{"chat":{"id":42},"text":"/start abc"}}""", """{"update_id":7,"message":5}""", """{"update_id":7,"message":null}""", """{"update_id":7,"message":[]}""").foreach { body =>
      assertEquals(read(body), Right(UnknownChat), body)
    }
  }

  test("a message wins over any other kind in one update, and a kind is read by its field") {
    assertEquals(seen(read("""{"update_id":7,"edited_message":{},"message":{"chat":{"id":42,"type":"private"},"text":"/start abc"}}""")), Right((42L, "abc")))
    assertEquals(read("""{"update_id":7,"edited_message":{},"channel_post":{},"callback_query":{}}"""), Right(EditedMessage))
    assertEquals(read("""{"update_id":7,"channel_post":{},"callback_query":{}}"""), Right(ChannelPost))
    assertEquals(read("""{"update_id":7,"edited_channel_post":{},"callback_query":{}}"""), Right(ChannelPost))
    assertEquals(read("""{"update_id":7,"callback_query":{}}"""), Right(CallbackQuery))
    assertEquals(read("""{"update_id":7}"""), Right(OtherKind))
    assertEquals(read("""{"update_id":7,"poll":{"id":"1"}}"""), Right(OtherKind))
  }

  test("a body that is no json, or no update with its id, is refused by type") {
    List("", " ", "{not json", "{\"update_id\":7", "/start abc", "\u0000", "{\"update_id\":7}}").foreach(body => assertEquals(read(body), Left(Refusal.NotJson), body))
    List("[]", "1", "\"x\"", "null", "true", "{}", """{"message":{"chat":{"id":42,"type":"private"},"text":"/start abc"}}""", """{"update_id":"7"}""", """{"update_id":null}""", """{"update_id":7.5}""", """{"update_id":7.0}""", """{"update_id":7e0}""", """[{"update_id":7}]""").foreach { body =>
      assertEquals(read(body), Left(Refusal.NotUpdate), body)
    }
  }

  private def padded(length: Int): String = {
    val open = """{"update_id":7,"pad":""""
    val close = """","message":{"chat":{"id":42,"type":"private"},"text":"/start abc"}}"""
    open + "x" * (length - open.length - close.length) + close
  }

  test("a body at the bound is read and one character more is refused before any scan") {
    assertEquals(MaxLength, 65536)
    assertEquals(padded(MaxLength).length, MaxLength)
    assertEquals(seen(read(padded(MaxLength))), Right((42L, "abc")))
    assertEquals(read(padded(MaxLength + 1)), Left(Refusal.TooLong))
    assertEquals(read("{" * (MaxLength + 1)), Left(Refusal.TooLong))
  }

  test("a body at the bound and one far over it are answered in bounded time") {
    def timed[A](run: => A): (A, Long) = {
      val began = System.nanoTime()
      val answer = run
      (answer, (System.nanoTime() - began) / 1000000)
    }
    val spaces = message("/start " + " " * 60000 + "abc")
    val far = padded(40000000)
    val (atBound, first) = timed(seen(read(padded(MaxLength))))
    val (blank, second) = timed(seen(read(spaces)))
    val (over, third) = timed(read(far))
    assertEquals(atBound, Right((42L, "abc")))
    assertEquals(blank, Right((42L, "abc")))
    assertEquals(over, Left(Refusal.TooLong))
    assert(first < 5000 && second < 5000 && third < 1000, s"$first ms, $second ms, $third ms")
  }

  test("no hostile body makes the reader throw") {
    val deep = "[" * 32768 + "]" * 32768
    val nested = "{\"a\":" * 9000 + "1" + "}" * 9000
    val bodies = List(deep, "[" * 65536, nested, "\"" + "\\" * 60001, "{\"update_id\":" + "9" * 60000 + "}", "{\"update_id\":1e999999999}", "{\"update_id\":7,\"message\":{\"chat\":{\"id\":" + "1" * 60000 + ",\"type\":\"private\"},\"text\":\"/start a\"}}", "\uD83D", "{\"update_id\":7,\"message\":{\"chat\":{\"id\":42,\"type\":\"private\"},\"text\":\"/start \\uD83D\"}}", message("/start " + "a" * 60000), message("/" + "start@" * 9000), message("/start" + "\t" * 30000))
    bodies.foreach { body =>
      val answer = Try(read(body))
      assert(answer.isSuccess, s"${body.take(40)}: $answer")
    }
    assertEquals(read(deep), Left(Refusal.NotJson))
    assertEquals(read("[" * 500 + "]" * 500), Left(Refusal.NotUpdate))
    assertEquals(text("/start " + "a" * 60000), Right(RefusedStart(StartParameter.Refusal.TooLong)))
    assertEquals(text("/start" + "\t" * 30000), Right(BareStart))
  }

  test("a start shown as text does not carry its parameter") {
    val shown = read(message("/start secret-link-token")).toString
    assert(shown.contains("Start(42,"), shown)
    assert(!shown.contains("secret-link-token"), shown)
  }
}
