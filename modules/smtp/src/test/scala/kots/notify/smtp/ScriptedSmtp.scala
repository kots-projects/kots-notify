package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource

import java.io.BufferedReader
import java.io.InputStreamReader
import java.net.InetAddress
import java.net.ServerSocket
import java.nio.charset.StandardCharsets
import java.util.concurrent.LinkedBlockingQueue

/** A server that says its replies in turn, one per line it hears, for answers no real server gives. */
final class ScriptedSmtp private (replies: List[String]) {

  private val server = new ServerSocket(0, 1, InetAddress.getLoopbackAddress)
  private val heard = new LinkedBlockingQueue[String]()

  private val thread = new Thread(() => {
    val socket = server.accept()
    try {
      val in = new BufferedReader(new InputStreamReader(socket.getInputStream, StandardCharsets.US_ASCII))
      val out = socket.getOutputStream
      replies.zipWithIndex.foreach { case (reply, index) =>
        if (index > 0) Option(in.readLine()).foreach(heard.add)
        out.write(s"$reply\r\n".getBytes(StandardCharsets.US_ASCII))
      }
      Option(in.readLine()).foreach(heard.add)
    } finally socket.close()
  })
  thread.setDaemon(true)
  thread.start()

  def port: Int = server.getLocalPort

  /** The lines the client sent, in order, once the script has run. */
  def lines: IO[List[String]] = IO.blocking {
    thread.join(5000L)
    val held = new java.util.ArrayList[String]()
    heard.drainTo(held)
    List.from(held.toArray(Array.empty[String]))
  }

  private def stop(): Unit = server.close()
}

object ScriptedSmtp {

  /** A server that says `replies` in turn, closed on release. */
  def resource(replies: List[String]): Resource[IO, ScriptedSmtp] =
    Resource.make(IO.blocking(new ScriptedSmtp(replies)))(server => IO.blocking(server.stop()))
}
