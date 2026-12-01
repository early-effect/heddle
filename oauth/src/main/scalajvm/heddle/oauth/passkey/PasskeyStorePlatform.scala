package heddle.oauth.passkey

import zio.{IO, ZIO, ZLayer}

import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}

private[passkey] object PasskeyStorePlatform:
  def file(path: String, capacity: Int): ZLayer[Any, PasskeyStoreError, PasskeyStore] =
    ZLayer.fromZIO {
      ZIO
        .attempt(Path.of(path))
        .mapError(e => PasskeyStoreError.Unreadable(e.getClass.getSimpleName))
        .flatMap { file =>
          load(file).flatMap { raw =>
            val decoded = raw match
              case None       => Right(Vector.empty[Passkey])
              case Some(text) => PasskeyStore.decode(text)
            ZIO.fromEither(decoded).flatMap { rows =>
              if rows.size > capacity then ZIO.fail(PasskeyStoreError.Capacity(capacity))
              else PasskeyStore.open(capacity, rows, text => save(file, text))
            }
          }
        }
    }

  private def load(path: Path): IO[PasskeyStoreError, Option[String]] =
    ZIO
      .attempt {
        if Files.notExists(path) then None
        else Some(Files.readString(path, StandardCharsets.UTF_8))
      }
      .mapError(e => PasskeyStoreError.Unreadable(e.getClass.getSimpleName))

  private def save(path: Path, text: String): IO[PasskeyStoreError, Unit] =
    ZIO
      .attempt {
        Option(path.getParent).foreach(parent => Files.createDirectories(parent))
        val name = Option(path.getFileName).map(_.toString).getOrElse("passkeys")
        val tmp  = path.resolveSibling(name + ".tmp")
        Files.writeString(tmp, text, StandardCharsets.UTF_8)
        tmp
      }
      .mapError(e => PasskeyStoreError.Unwritable(e.getClass.getSimpleName))
      .flatMap(replace(_, path))

  private def replace(tmp: Path, dest: Path): IO[PasskeyStoreError, Unit] =
    ZIO
      .attempt(Files.move(tmp, dest, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING))
      .unit
      .catchSome { case _: AtomicMoveNotSupportedException =>
        ZIO.attempt(Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING)).unit
      }
      .mapError(e => PasskeyStoreError.Unwritable(e.getClass.getSimpleName))
end PasskeyStorePlatform
