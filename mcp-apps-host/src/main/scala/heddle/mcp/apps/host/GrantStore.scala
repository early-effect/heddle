package heddle.mcp.apps.host

import heddle.mcp.apps.UiUri
import heddle.mcp.protocol.{CanonicalArgs, ToolName}
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, IO, Ref, Scope, Semaphore, UIO, ULayer, ZIO, ZLayer}

/** Why a grant file could not be read, written, or applied. Text is an exception class name, never a path or a file
  * body.
  */
enum GrantStoreError:
  case Unreadable(kind: String)
  case Undecodable
  case Unwritable(kind: String)
  case Unavailable
  case Capacity(limit: Int)

  /** The file is the pre-pattern array. It is not loaded: those rows meant any arguments. */
  case Legacy

  /** `version` is present and is not [[heddle.mcp.apps.host.GrantSnapshot.Version]]. */
  case UnsupportedVersion(version: Int)
end GrantStoreError

/** How long a remembered grant lives. `Session` dies with the scope that remembered it. `UntilRevoked` stays until
  * [[heddle.mcp.apps.host.GrantStore.revoke]] and, on a file store, across a restart.
  */
enum GrantLifetime:
  case Session, UntilRevoked

  private[host] def wire: String = this match
    case Session      => "session"
    case UntilRevoked => "untilRevoked"
end GrantLifetime

object GrantLifetime:
  private[host] def fromWire(raw: String): Option[GrantLifetime] = raw match
    case "session"      => Some(Session)
    case "untilRevoked" => Some(UntilRevoked)
    case _              => None

/** One server, view, and tool. The pattern is the rest of the grant: a call matches only when its canonical arguments
  * satisfy that pattern.
  */
final case class GrantKey(server: ServerName, view: UiUri, tool: ToolName)

/** One stored answer. Two patterns for the same server, view, and tool are two grants. */
final case class StoredGrant(key: GrantKey, lifetime: GrantLifetime, pattern: GrantPattern)

private[host] final case class GrantId(key: GrantKey, pattern: GrantPattern)

/** The grants a file store writes. Version [[Version]] is `{version, grants}` and each grant carries its pattern. A
  * file with no version, and the old JSON array, is [[heddle.mcp.apps.host.GrantStoreError.Legacy]]: those rows named
  * no arguments, and loading them would allow any call. Any other version is
  * [[heddle.mcp.apps.host.GrantStoreError.UnsupportedVersion]]. Only `untilRevoked` rows are kept on load.
  */
object GrantSnapshot:
  val Version: Int = 1

  def encode(grants: Vector[StoredGrant]): String =
    Json
      .Obj(
        "version" -> Json.Num(Version),
        "grants"  -> Json.Arr(Chunk.fromIterable(grants.map(row))),
      )
      .toJson

  def decode(raw: String): Either[GrantStoreError, Vector[StoredGrant]] =
    if raw.trim.isEmpty then Right(Vector.empty)
    else
      raw.fromJson[Json] match
        case Left(_)              => Left(GrantStoreError.Undecodable)
        case Right(_: Json.Arr)   => Left(GrantStoreError.Legacy)
        case Right(obj: Json.Obj) => versioned(obj)
        case Right(_)             => Left(GrantStoreError.Undecodable)

  private def versioned(obj: Json.Obj): Either[GrantStoreError, Vector[StoredGrant]] =
    obj.get("version") match
      case None              => Left(GrantStoreError.Legacy)
      case Some(Json.Num(n)) =>
        val version = scala.math.BigDecimal(n)
        if version.isWhole && version.isValidInt then
          version.toInt match
            case Version => grants(obj)
            case other   => Left(GrantStoreError.UnsupportedVersion(other))
        else Left(GrantStoreError.Undecodable)
      case Some(_) => Left(GrantStoreError.Undecodable)

  private def grants(obj: Json.Obj): Either[GrantStoreError, Vector[StoredGrant]] =
    obj.get("grants") match
      case Some(Json.Arr(rows)) =>
        rows.foldLeft[Either[GrantStoreError, Vector[StoredGrant]]](Right(Vector.empty)) { (acc, row) =>
          acc.flatMap { soFar =>
            one(row).flatMap { grant =>
              val id = GrantId(grant.key, grant.pattern.normalized)
              if soFar.exists(stored => GrantId(stored.key, stored.pattern.normalized) == id) then
                Left(GrantStoreError.Undecodable)
              else Right(soFar :+ grant)
            }
          }
        }
      case _ => Left(GrantStoreError.Undecodable)

  private def row(grant: StoredGrant): Json =
    Json.Obj(
      "server"   -> Json.Str(grant.key.server.value),
      "view"     -> Json.Str(grant.key.view.value),
      "tool"     -> Json.Str(grant.key.tool.value),
      "lifetime" -> Json.Str(grant.lifetime.wire),
      "pattern"  -> GrantPattern.toJson(grant.pattern),
    )

  private def one(row: Json): Either[GrantStoreError, StoredGrant] =
    row match
      case obj: Json.Obj =>
        for
          server  <- text(obj, "server").flatMap(s => ServerName.from(s).left.map(_ => GrantStoreError.Undecodable))
          view    <- text(obj, "view").flatMap(s => UiUri.from(s).left.map(_ => GrantStoreError.Undecodable))
          tool    <- text(obj, "tool").flatMap(s => ToolName.from(s).left.map(_ => GrantStoreError.Undecodable))
          life    <- text(obj, "lifetime").flatMap(s => GrantLifetime.fromWire(s).toRight(GrantStoreError.Undecodable))
          pattern <- obj.get("pattern").map(GrantPattern.fromJson).getOrElse(Left(GrantStoreError.Undecodable))
        yield StoredGrant(GrantKey(server, view, tool), life, pattern.normalized)
      case _ => Left(GrantStoreError.Undecodable)

  private def text(obj: Json.Obj, name: String): Either[GrantStoreError, String] =
    obj.fields.collectFirst { case (`name`, Json.Str(s)) => s }.toRight(GrantStoreError.Undecodable)
end GrantSnapshot

/** Durable allow-for-session and allow-until-revoked grants. The default layer is memory. A file layer is opt-in and
  * JVM-only.
  *
  * Each `remember` is tied to the current scope. A session grant is dropped when that scope closes. An until-revoked
  * grant is kept, and [[heddle.mcp.apps.host.GrantStore.revoke]] drops either kind. Capacity is the most live grants
  * the store will accept. A file loads only until-revoked rows, drops session rows, and when it is over capacity keeps
  * the newest.
  */
trait GrantStore:
  /** The lifetime of a grant for `key` whose pattern admits the canonical form of `arguments`, if there is one.
    * Until-revoked wins when both a session grant and an until-revoked grant admit the call.
    */
  def covers(key: GrantKey, arguments: Json.Obj): IO[GrantStoreError, Option[GrantLifetime]]
  def remember(key: GrantKey, lifetime: GrantLifetime, pattern: GrantPattern): ZIO[Scope, GrantStoreError, Unit]
  def revoke(key: GrantKey): IO[GrantStoreError, Unit]

object GrantStore:
  val DefaultCapacity: Int = 256

  def memory: ULayer[GrantStore] =
    memory(DefaultCapacity)

  def memory(capacity: Int): ULayer[GrantStore] =
    ZLayer.scoped(openMemory(capacity))

  /** Loads and writes `path`. JVM-only. JS fails the layer with [[heddle.mcp.apps.host.GrantStoreError.Unavailable]].
    */
  def file(path: String): ZLayer[Any, GrantStoreError, GrantStore] =
    file(path, DefaultCapacity)

  def file(path: String, capacity: Int): ZLayer[Any, GrantStoreError, GrantStore] =
    GrantStorePlatform.file(path, math.max(capacity, 1))

  private[host] def openMemory(capacity: Int): ZIO[Scope, Nothing, GrantStore] =
    for
      book <- Book.make(math.max(capacity, 1), Journal.memory, Vector.empty)
      _    <- ZIO.addFinalizer(book.seal)
    yield book

  private[host] def open(capacity: Int, journal: Journal): ZIO[Scope, GrantStoreError, GrantStore] =
    val cap = math.max(capacity, 1)
    for
      loaded  <- journal.load
      decoded <- loaded match
        case None      => ZIO.succeed(Vector.empty[StoredGrant])
        case Some(raw) => ZIO.fromEither(GrantSnapshot.decode(raw))
      pruned  = prune(decoded, cap)
      encoded = GrantSnapshot.encode(pruned)
      _ <- loaded match
        case Some(raw) if raw != encoded => journal.save(encoded)
        case _                           => ZIO.unit
      book <- Book.make(cap, journal, pruned)
      _    <- ZIO.addFinalizer(book.seal)
    yield book

  private def prune(decoded: Vector[StoredGrant], capacity: Int): Vector[StoredGrant] =
    val durable = decoded.filter(_.lifetime == GrantLifetime.UntilRevoked)
    if durable.length <= capacity then durable else durable.takeRight(capacity)

  private[host] trait Journal:
    def load: IO[GrantStoreError, Option[String]]
    def save(text: String): IO[GrantStoreError, Unit]

  private[host] object Journal:
    val memory: Journal = new Journal:
      def load: IO[GrantStoreError, Option[String]]     = ZIO.none
      def save(text: String): IO[GrantStoreError, Unit] = ZIO.succeed(text).unit

  private final class Row(val kept: Ref[Boolean], val retains: Ref[Int])

  private final class Book(
      capacity: Int,
      journal: Journal,
      rows: Ref[Vector[StoredGrant]],
      live: Ref[Map[GrantId, Row]],
      permit: Semaphore,
      closed: Ref[Boolean],
  ) extends GrantStore:
    def seal: UIO[Unit] = closed.set(true)

    def covers(key: GrantKey, arguments: Json.Obj): IO[GrantStoreError, Option[GrantLifetime]] =
      val canonical = CanonicalArgs.obj(arguments)
      lock {
        rows.get.map { current =>
          val hits = current.filter(grant => grant.key == key && grant.pattern.admits(canonical))
          hits.find(_.lifetime == GrantLifetime.UntilRevoked).orElse(hits.headOption).map(_.lifetime)
        }
      }

    def remember(key: GrantKey, lifetime: GrantLifetime, pattern: GrantPattern): ZIO[Scope, GrantStoreError, Unit] =
      val stored = pattern.normalized
      ZIO.scopeWith { scope =>
        lock(admit(key, lifetime, stored)).flatMap { added =>
          if added then scope.addFinalizer(release(GrantId(key, stored))) else ZIO.unit
        }
      }

    def revoke(key: GrantKey): IO[GrantStoreError, Unit] =
      lock {
        closed.get.flatMap { done =>
          if done then ZIO.unit
          else
            rows.get.flatMap { current =>
              val ids = current.collect {
                case grant if grant.key == key => GrantId(grant.key, grant.pattern.normalized)
              }
              ZIO.foreachDiscard(ids)(erase)
            }
        }
      }

    private def install(initial: Vector[StoredGrant]): UIO[Unit] =
      ZIO.foreachDiscard(initial) { grant =>
        for
          kept    <- Ref.make(true)
          retains <- Ref.make(0)
          _       <- live.update(_ + (GrantId(grant.key, grant.pattern.normalized) -> new Row(kept, retains)))
        yield ()
      }

    private def admit(key: GrantKey, lifetime: GrantLifetime, pattern: GrantPattern): IO[GrantStoreError, Boolean] =
      val id = GrantId(key, pattern)
      closed.get.flatMap { done =>
        if done then ZIO.succeed(false)
        else
          rows.get.flatMap { current =>
            current.find(grant => GrantId(grant.key, grant.pattern.normalized) == id) match
              case Some(existing) =>
                val nextLife =
                  if existing.lifetime == GrantLifetime.UntilRevoked || lifetime == GrantLifetime.UntilRevoked then
                    GrantLifetime.UntilRevoked
                  else GrantLifetime.Session
                val next = current.map { grant =>
                  if GrantId(grant.key, grant.pattern.normalized) == id then grant.copy(lifetime = nextLife)
                  else grant
                }
                commit(next) *> bump(id, nextLife == GrantLifetime.UntilRevoked).as(true)
              case None if current.length >= capacity =>
                ZIO.fail(GrantStoreError.Capacity(capacity))
              case None =>
                commit(current :+ StoredGrant(key, lifetime, pattern)) *>
                  bump(id, lifetime == GrantLifetime.UntilRevoked).as(true)
          }
      }

    private def bump(key: GrantId, keep: Boolean): UIO[Unit] =
      live.get.flatMap { map =>
        map.get(key) match
          case Some(row) => row.retains.update(_ + 1) *> row.kept.update(already => already || keep)
          case None      =>
            for
              kept    <- Ref.make(keep)
              retains <- Ref.make(1)
              _       <- live.update(_ + (key -> new Row(kept, retains)))
            yield ()
      }

    private def release(key: GrantId): UIO[Unit] =
      lock {
        live.get.flatMap { map =>
          map.get(key) match
            case None      => ZIO.unit
            case Some(row) =>
              row.retains.updateAndGet(_ - 1).flatMap { left =>
                row.kept.get.flatMap { kept =>
                  if left > 0 || kept then ZIO.unit else erase(key)
                }
              }
        }
      }.catchAll(_ => ZIO.unit)

    private def erase(id: GrantId): IO[GrantStoreError, Unit] =
      rows.get.flatMap { current =>
        if current.exists(grant => GrantId(grant.key, grant.pattern.normalized) == id) then
          commit(current.filterNot(grant => GrantId(grant.key, grant.pattern.normalized) == id)) *>
            live.update(_ - id)
        else ZIO.unit
      }

    private def commit(next: Vector[StoredGrant]): IO[GrantStoreError, Unit] =
      val durable = next.filter(_.lifetime == GrantLifetime.UntilRevoked)
      journal.save(GrantSnapshot.encode(durable)) *> rows.set(next)

    private def lock[E, A](body: IO[E, A]): IO[E, A] =
      permit.withPermit(body)
  end Book

  private object Book:
    def make(capacity: Int, journal: Journal, initial: Vector[StoredGrant]): UIO[Book] =
      for
        rows   <- Ref.make(initial)
        live   <- Ref.make(Map.empty[GrantId, Row])
        permit <- Semaphore.make(1)
        closed <- Ref.make(false)
        book = new Book(capacity, journal, rows, live, permit, closed)
        _ <- book.install(initial)
      yield book
end GrantStore
