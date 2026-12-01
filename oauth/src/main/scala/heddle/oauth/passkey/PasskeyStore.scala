package heddle.oauth.passkey

import heddle.crypto.P256Public
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, IO, Ref, Semaphore, UIO, ULayer, ZIO, ZLayer}

/** Why a credential could not be stored or updated. Text on an I/O fault is an exception class name, never a path or a
  * file body.
  */
enum PasskeyStoreError:
  case Unknown
  case Counter
  case Duplicate
  case EmptyId
  case Capacity(limit: Int)
  case Key(error: CoseError)
  case Unreadable(kind: String)
  case Undecodable
  case Unwritable(kind: String)
  case Unavailable
  case UnsupportedVersion(version: Int)

/** One credential. `coseKey` is the public COSE_Key that was registered. `signCount` is the last counter the server
  * accepted.
  */
final case class Passkey(
    id: Chunk[Byte],
    coseKey: Chunk[Byte],
    publicKey: P256Public,
    signCount: Long,
    userHandle: Option[Chunk[Byte]],
)

/** Credential records for assertion checks. The default layer is memory. A file layer is opt-in and JVM-only: JS fails
  * the layer with [[PasskeyStoreError.Unavailable]].
  */
trait PasskeyStore:
  def get(id: Chunk[Byte]): UIO[Option[Passkey]]
  def register(id: Chunk[Byte], coseKey: Chunk[Byte], userHandle: Option[Chunk[Byte]]): IO[PasskeyStoreError, Unit]

  /** Accept `signCount` only when it moves forward, or when both the stored count and this one are zero. */
  def witness(id: Chunk[Byte], signCount: Long): IO[PasskeyStoreError, Unit]
end PasskeyStore

object PasskeyStore:
  val DefaultCapacity: Int = 256
  val Version: Int         = 1

  def memory: ULayer[PasskeyStore] =
    memory(DefaultCapacity)

  def memory(capacity: Int): ULayer[PasskeyStore] =
    ZLayer.fromZIO(open(math.max(capacity, 1), Vector.empty, _ => ZIO.unit))

  /** Loads and writes `path`. JVM-only. */
  def file(path: String): ZLayer[Any, PasskeyStoreError, PasskeyStore] =
    file(path, DefaultCapacity)

  def file(path: String, capacity: Int): ZLayer[Any, PasskeyStoreError, PasskeyStore] =
    PasskeyStorePlatform.file(path, math.max(capacity, 1))

  private[passkey] def open(
      capacity: Int,
      loaded: Vector[Passkey],
      save: String => IO[PasskeyStoreError, Unit],
  ): UIO[PasskeyStore] =
    for
      rows <- Ref.make(loaded.map(row => row.id -> row).toMap)
      gate <- Semaphore.make(1)
    yield Store(rows, capacity, gate, save)

  private[passkey] def decode(raw: String): Either[PasskeyStoreError, Vector[Passkey]] =
    if raw.trim.isEmpty then Right(Vector.empty)
    else
      raw.fromJson[Json] match
        case Right(obj: Json.Obj) => versioned(obj)
        case _                    => Left(PasskeyStoreError.Undecodable)

  private[passkey] def encode(rows: Iterable[Passkey]): String =
    Json
      .Obj(
        "version"     -> Json.Num(Version),
        "credentials" -> Json.Arr(Chunk.fromIterable(rows.map(row))),
      )
      .toJson

  /** A counter regresses when either side is nonzero and the new value is not strictly greater. Two zeros are a
    * credential that does not implement a counter.
    */
  private[passkey] def regresses(stored: Long, next: Long): Boolean =
    (stored != 0L || next != 0L) && next <= stored

  private def versioned(obj: Json.Obj): Either[PasskeyStoreError, Vector[Passkey]] =
    obj.get("version") match
      case Some(Json.Num(n)) =>
        val version = scala.math.BigDecimal(n)
        if version.isWhole && version.isValidInt then
          version.toInt match
            case Version => credentials(obj)
            case other   => Left(PasskeyStoreError.UnsupportedVersion(other))
        else Left(PasskeyStoreError.Undecodable)
      case _ => Left(PasskeyStoreError.Undecodable)

  private def credentials(obj: Json.Obj): Either[PasskeyStoreError, Vector[Passkey]] =
    obj.get("credentials") match
      case Some(Json.Arr(rows)) =>
        rows.foldLeft[Either[PasskeyStoreError, Vector[Passkey]]](Right(Vector.empty)) { (acc, row) =>
          acc.flatMap { soFar =>
            one(row).flatMap { passkey =>
              if soFar.exists(stored => stored.id == passkey.id) then Left(PasskeyStoreError.Undecodable)
              else Right(soFar :+ passkey)
            }
          }
        }
      case _ => Left(PasskeyStoreError.Undecodable)

  private def one(row: Json): Either[PasskeyStoreError, Passkey] =
    row match
      case obj: Json.Obj =>
        for
          id     <- field(obj, "id")
          cose   <- field(obj, "coseKey")
          count  <- counter(obj)
          handle <- handle(obj)
          public <- CoseKey.p256(cose).left.map(PasskeyStoreError.Key(_))
        yield Passkey(id, cose, public, count, handle)
      case _ => Left(PasskeyStoreError.Undecodable)

  private def field(obj: Json.Obj, name: String): Either[PasskeyStoreError, Chunk[Byte]] =
    obj.get(name) match
      case Some(Json.Str(raw)) => B64.decode(raw).left.map(_ => PasskeyStoreError.Undecodable)
      case _                   => Left(PasskeyStoreError.Undecodable)

  private def counter(obj: Json.Obj): Either[PasskeyStoreError, Long] =
    obj.get("signCount") match
      case Some(Json.Num(n)) =>
        val value = scala.math.BigDecimal(n)
        if value.isWhole && value >= 0 && value <= BigDecimal(4294967295L) then Right(value.toLong)
        else Left(PasskeyStoreError.Undecodable)
      case _ => Left(PasskeyStoreError.Undecodable)

  private def handle(obj: Json.Obj): Either[PasskeyStoreError, Option[Chunk[Byte]]] =
    obj.get("userHandle") match
      case None | Some(Json.Null) => Right(None)
      case Some(Json.Str(raw))    => B64.decode(raw).left.map(_ => PasskeyStoreError.Undecodable).map(Some(_))
      case _                      => Left(PasskeyStoreError.Undecodable)

  private def row(passkey: Passkey): Json =
    Json.Obj(
      Chunk(
        "id"         -> Json.Str(B64.encode(passkey.id)),
        "coseKey"    -> Json.Str(B64.encode(passkey.coseKey)),
        "signCount"  -> Json.Num(passkey.signCount),
        "userHandle" -> passkey.userHandle.fold(Json.Null)(h => Json.Str(B64.encode(h))),
      )
    )

  private final class Store(
      rows: Ref[Map[Chunk[Byte], Passkey]],
      capacity: Int,
      gate: Semaphore,
      save: String => IO[PasskeyStoreError, Unit],
  ) extends PasskeyStore:
    def get(id: Chunk[Byte]): UIO[Option[Passkey]] =
      rows.get.map(_.get(id))

    def register(id: Chunk[Byte], coseKey: Chunk[Byte], userHandle: Option[Chunk[Byte]]): IO[PasskeyStoreError, Unit] =
      if id.isEmpty then ZIO.fail(PasskeyStoreError.EmptyId)
      else
        CoseKey.p256(coseKey) match
          case Left(error)   => ZIO.fail(PasskeyStoreError.Key(error))
          case Right(public) =>
            val passkey = Passkey(id, coseKey, public, 0L, userHandle)
            mutate { current =>
              if current.contains(id) then Left(PasskeyStoreError.Duplicate)
              else if current.size >= capacity then Left(PasskeyStoreError.Capacity(capacity))
              else Right(current.updated(id, passkey))
            }

    def witness(id: Chunk[Byte], signCount: Long): IO[PasskeyStoreError, Unit] =
      mutate { current =>
        current.get(id) match
          case None                                                     => Left(PasskeyStoreError.Unknown)
          case Some(passkey) if regresses(passkey.signCount, signCount) => Left(PasskeyStoreError.Counter)
          case Some(passkey) => Right(current.updated(id, passkey.copy(signCount = signCount)))
      }

    private def mutate(
        step: Map[Chunk[Byte], Passkey] => Either[PasskeyStoreError, Map[Chunk[Byte], Passkey]]
    ): IO[PasskeyStoreError, Unit] =
      gate.withPermit {
        rows.get.flatMap { current =>
          step(current) match
            case Left(error) => ZIO.fail(error)
            case Right(next) =>
              rows.set(next) *> save(encode(next.values))
        }
      }
  end Store
end PasskeyStore
