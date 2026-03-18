package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.util.Comparator

/** A temporary directory holding the given files, removed on release. */
object TestDirectory {

  def resource(files: Map[String, String]): Resource[IO, Path] =
    Resource.make(IO.blocking {
      val dir = Files.createTempDirectory("smtp")
      files.foreach { case (name, content) => Files.write(dir.resolve(name), content.getBytes(StandardCharsets.UTF_8)) }
      dir
    })(remove)

  def remove(dir: Path): IO[Unit] =
    IO.blocking {
      val held = Files.walk(dir)
      try held.sorted(Comparator.reverseOrder[Path]()).forEach(path => Files.delete(path))
      finally held.close()
    }
}
