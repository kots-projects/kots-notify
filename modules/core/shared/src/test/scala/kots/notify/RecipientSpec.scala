package kots.notify

import munit.FunSuite

/** An address a channel can accept, or the reason it cannot be one. */
class RecipientSpec extends FunSuite {

  test("an email address is trimmed and refused when it is not one") {
    val held = Recipient.email("  ada@example.test  ").toOption.get
    assertEquals(held.channel, Channel.Email)
    assertEquals(held.address, "ada@example.test")
    assert(Recipient.email("").isLeft)
    assert(Recipient.email("ada.example.test").isLeft)
    assert(Recipient.email("@example.test").isLeft)
    assert(Recipient.email("ada@").isLeft)
    assert(Recipient.email("   ").isLeft)
  }

  test("an email address that would break the mail envelope is refused") {
    assert(Recipient.email("ada@example.test\r\nRCPT TO:<eve@example.test>").isLeft)
    assert(Recipient.email("ada@example.test>").isLeft)
    assert(Recipient.email("ada smith@example.test").isLeft)
  }

  test("an sms address carries a country code and only its digits") {
    val held = Recipient.sms("+44 7700 900123").toOption.get
    assertEquals(held.channel, Channel.Sms)
    assertEquals(held.address, "+447700900123")
    assertEquals(Recipient.sms("+44-7700-900123").toOption.get.address, "+447700900123")
    assert(Recipient.sms("07700900123").isLeft)
    assert(Recipient.sms("no digits here").isLeft)
    assert(Recipient.sms("+").isLeft)
  }

  test("a sms address with a letter, a second plus or a non-ascii digit is refused") {
    assert(Recipient.sms("+44 7700 900abc").isLeft)
    assert(Recipient.sms("++44 7700 900123").isLeft)
    assert(Recipient.sms("+\u0661\u0662\u0663").isLeft)
  }

  test("a chat address is a name for slack and a number for telegram") {
    val chat = Recipient.slack(" #bookings ").toOption.get
    assertEquals(chat.channel, Channel.Slack)
    assertEquals(chat.address, "#bookings")
    val bot = Recipient.telegram(" 123456 ").toOption.get
    assertEquals(bot.channel, Channel.Telegram)
    assertEquals(bot.address, "123456")
    assert(Recipient.slack(" ").isLeft)
    assert(Recipient.telegram("@someone").isLeft)
  }

  test("the channel decides which rule an address is read against") {
    assertEquals(Recipient.parse(Channel.Email, "ada@example.test").toOption.get.channel, Channel.Email)
    assertEquals(Recipient.parse(Channel.Sms, "+447700900123").toOption.get.channel, Channel.Sms)
    assertEquals(Recipient.parse(Channel.Slack, "#bookings").toOption.get.channel, Channel.Slack)
    assertEquals(Recipient.parse(Channel.Telegram, "123456").toOption.get.channel, Channel.Telegram)
    assert(Recipient.parse(Channel.Telegram, "ada@example.test").isLeft)
  }

  test("a channel names itself the way the plugin of it is written") {
    assertEquals(Channel.Email.name, "Email")
    assertEquals(Channel.Sms.name, "Sms")
    assertEquals(Channel.Slack.name, "Slack")
    assertEquals(Channel.Telegram.name, "Telegram")
  }
}