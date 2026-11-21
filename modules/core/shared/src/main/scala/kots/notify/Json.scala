package kots.notify

/** The JSON escapes a chat channel's payload needs, written once so both agree. */
object Json {

  /** A body carried as a JSON string value. */
  def text(raw: String): String =
    raw.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case '\b' => "\\b"
      case '\f' => "\\f"
      case c if c < ' ' => f"\\u${c.toInt}%04x"
      case c    => c.toString
    }

  /** An identifier carried as a JSON string value, where a newline is not expected. */
  def identifier(raw: String): String =
    raw.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case c    => c.toString
    }
}