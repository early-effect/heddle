package heddle.mcp.apps.host

import zio.{IO, ZIO, ZLayer}

import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}

private[host] object GrantStorePlatform:
  def file(path: String, capacity: Int): ZLayer[Any, GrantStoreError, GrantStore] =
    ZLayer.scoped {
      ZIO
        .attempt(Path.of(path))
        .mapError(e => GrantStoreError.Unreadable(e.getClass.getSimpleName))
        .flatMap(file => GrantStore.open(capacity, new FileJournal(file)))
    }

  private final class FileJournal(path: Path) extends GrantStore.Journal:
    def load: IO[GrantStoreError, Option[String]] =
      ZIO
        .attempt {
          if Files.notExists(path) then None
          else Some(Files.readString(path, StandardCharsets.UTF_8))
        }
        .mapError(e => GrantStoreError.Unreadable(e.getClass.getSimpleName))

    def save(text: String): IO[GrantStoreError, Unit] =
      ZIO
        .attempt {
          Option(path.getParent).foreach(parent => Files.createDirectories(parent))
          val name = Option(path.getFileName).map(_.toString).getOrElse("grants")
          val tmp  = path.resolveSibling(name + ".tmp")
          Files.writeString(tmp, text, StandardCharsets.UTF_8)
          tmp
        }
        .mapError(e => GrantStoreError.Unwritable(e.getClass.getSimpleName))
        .flatMap(replace(_, path))

    private def replace(tmp: Path, dest: Path): IO[GrantStoreError, Unit] =
      ZIO
        .attempt(Files.move(tmp, dest, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING))
        .unit
        .catchSome { case _: AtomicMoveNotSupportedException =>
          ZIO.attempt(Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING)).unit
        }
        .mapError(e => GrantStoreError.Unwritable(e.getClass.getSimpleName))
  end FileJournal
end GrantStorePlatform
