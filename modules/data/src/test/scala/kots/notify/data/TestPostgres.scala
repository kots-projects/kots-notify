package kots.notify.data

import cats.effect.IO
import kots.data.net.NetConnector
import kots.data.pg.{Pg, PgSettings, Security}
import kots.data.{Database, DatabaseName, Endpoint, Login, Secret, User}

import java.io.ByteArrayInputStream
import scala.concurrent.duration._
import scala.sys.process.{Process, ProcessLogger}
import scala.util.Try

/** A disposable postgres in a container, carrying the delivery log table. */
final class TestPostgres {

  private val Password = "kots"

  private var container: Option[String] = None
  private var port: Option[Int] = None

  def start(): Unit = {
    val name = s"kots-notify-pg-${java.lang.Long.toHexString(System.nanoTime())}"
    val started = Process(
      Seq("docker", "run", "-d", "--rm", "--name", name, "--tmpfs", "/var/lib/postgresql",
        "-e", s"POSTGRES_PASSWORD=$Password", "-p", "127.0.0.1::5432", "docker.io/library/postgres:18")
    ).!(ProcessLogger(_ => (), _ => ()))
    if (started != 0) sys.error("docker could not start postgres")
    container = Some(name)
    port = Some(await("no published port")(() => Try(publishedPort(name)).getOrElse("")).toInt)
    await("postgres did not answer")(() => Try(psql("SELECT 1")).map(_ => "ready").getOrElse(""))
    execute(DeliveryTable.Default.schema)
  }

  def stop(): Unit = {
    container.foreach(name => Try(Process(Seq("docker", "rm", "-f", "-v", name)).!(ProcessLogger(_ => (), _ => ()))))
    container = None
    port = None
  }

  /** The database as the owner of the tables holds it. */
  def owner: Database[IO] = Pg.database(connector, settings("postgres"))

  private val connector = NetConnector[IO](60.seconds)

  private def settings(user: String): PgSettings =
    (for {
      endpoint <- Endpoint.parse("127.0.0.1", port.get)
      as <- User.parse(user)
      on <- DatabaseName.parse("postgres")
      login <- Login(endpoint, as, on, Secret(Password))
    } yield PgSettings(login, Security.Plaintext)).fold(sys.error(_), identity)

  /** Runs the statements as the owner. */
  def execute(sql: String): Unit = { psql(sql); () }

  private def psql(sql: String): String = {
    val command = Seq("docker", "exec", "-i", "-e", s"PGPASSWORD=$Password", container.get,
      "psql", "-h", "127.0.0.1", "-U", "postgres", "-v", "ON_ERROR_STOP=1", "-q", "-f", "-")
    (Process(command) #< new ByteArrayInputStream(sql.getBytes("UTF-8"))).!!(ProcessLogger(_ => ()))
  }

  private def publishedPort(name: String): String =
    Process(Seq("docker", "port", name, "5432")).!!(ProcessLogger(_ => ())).trim.split(":").last

  private def await(reason: String)(probe: () => String): String = {
    val deadline = System.nanoTime() + 60L * 1000000000L
    var answer = ""
    while (System.nanoTime() < deadline && { answer = probe(); answer.isEmpty }) Thread.sleep(500L)
    if (answer.isEmpty) sys.error(reason)
    answer
  }
}
