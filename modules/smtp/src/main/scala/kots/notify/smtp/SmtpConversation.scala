package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource
import cats.syntax.all._
import kots.notify.RefusalKind

/** A connection greeted, secured and logged in, QUIT said before it closes. */
private[smtp] object SmtpConversation {

  def open(config: SmtpConfig): Resource[IO, SmtpWire] =
    for {
      plain <- SmtpWire.connect(config)
      wire <- config.security match {
        case SmtpSecurity.Tls(context) => plain.upgrade(config.host, config.port, context)
        case _                         => Resource.pure[IO, SmtpWire](plain)
      }
      _ <- Resource.eval(wire.expect(SmtpCode.Ready, RefusalKind.Remote))
      greeted <- Resource.eval(greet(wire, config))
      secured <- secure(wire, greeted, config)
      (ready, extensions) = secured
      _ <- Resource.onFinalize(quit(ready))
      _ <- Resource.eval(config.credentials.traverse_(login(ready, extensions, _)))
    } yield ready

  /** The envelope of one mail: sender, recipient, and the request to send it. */
  def envelope(from: String, recipient: String): List[SmtpStep] =
    List(
      SmtpStep(s"MAIL FROM:<$from>", SmtpCode.Ok, RefusalKind.Remote),
      SmtpStep(s"RCPT TO:<$recipient>", SmtpCode.Ok, RefusalKind.Recipient),
      SmtpStep("DATA", SmtpCode.StartInput, RefusalKind.Remote),
    )

  private def greet(wire: SmtpWire, config: SmtpConfig): IO[SmtpExtensions] =
    wire.step(SmtpStep(s"EHLO ${config.client}", SmtpCode.Ok, RefusalKind.Remote)).map(SmtpExtensions.of)

  private def secure(wire: SmtpWire, extensions: SmtpExtensions, config: SmtpConfig): Resource[IO, (SmtpWire, SmtpExtensions)] =
    config.security match {
      case SmtpSecurity.StartTls(context) if extensions.startTls =>
        Resource.eval(wire.step(SmtpStep("STARTTLS", SmtpCode.Ready, RefusalKind.Remote))) *>
          wire.upgrade(config.host, config.port, context).evalMap(tls => greet(tls, config).tupleLeft(tls))
      case SmtpSecurity.StartTls(_) =>
        Resource.eval(quit(wire) *> IO.raiseError(SmtpFailure.Unsupported("STARTTLS", extensions.offered)))
      case _ => Resource.pure((wire, extensions))
    }

  private def login(wire: SmtpWire, extensions: SmtpExtensions, credentials: SmtpCredentials): IO[Unit] =
    extensions.mechanism match {
      case Some(mechanism) => mechanism.exchange(credentials).traverse_(wire.step)
      case None            => IO.raiseError(SmtpFailure.Unsupported("login this client speaks", extensions.offered))
    }

  private def quit(wire: SmtpWire): IO[Unit] = wire.step(SmtpStep("QUIT", SmtpCode.Closing, RefusalKind.Remote)).attempt.void
}
