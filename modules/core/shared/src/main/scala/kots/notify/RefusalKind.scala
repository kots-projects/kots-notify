package kots.notify

/** What stood in the way of a refused send. */
sealed abstract class RefusalKind extends Product with Serializable

object RefusalKind {

  /** The remote was not reached, or the conversation with it broke. */
  case object Unreachable extends RefusalKind

  /** The remote refused the login for good. */
  case object Credentials extends RefusalKind

  /** The remote refused the recipient for good. */
  case object Recipient extends RefusalKind

  /** The remote answered and refused. */
  case object Remote extends RefusalKind

  /** Refused here, before any remote was asked. */
  case object Local extends RefusalKind
}
