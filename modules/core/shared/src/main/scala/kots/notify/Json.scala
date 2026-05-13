package kots.notify

/** The two JSON escapes a chat channel's payload needs, written once so both agree. */
object Json {

  /** A body carried as a JSON string value. */
  def text(raw: String): String =
    raw.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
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