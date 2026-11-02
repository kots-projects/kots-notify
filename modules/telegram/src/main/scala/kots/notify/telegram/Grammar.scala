package kots.notify.telegram

private[telegram] object Grammar {

  /** One of A-Z a-z 0-9 and the underscore. */
  def word(c: Char): Boolean = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_'

  /** One of A-Z a-z 0-9 _ and -, the letters of a link parameter. */
  def token(c: Char): Boolean = word(c) || c == '-'
}
