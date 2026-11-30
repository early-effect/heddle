package heddle.mcp.apps.host

import heddle.mcp.apps.UiUri
import heddle.mcp.protocol.ToolName
import zio.*
import zio.json.ast.Json
import zio.test.*

/** A grant lives in the scope that remembered it, unless it is until-revoked, and the store will not grow past its
  * capacity.
  */
object GrantStoreSpec extends ZIOSpecDefault:
  private val view = UiUri("ui://counter/view")

  private inline def key(inline tool: String): GrantKey =
    GrantKey(ServerName("counter"), view, ToolName(tool))

  private val inc   = key("inc")
  private val reset = key("reset")
  private val exact = GrantPattern.exact(Json.Obj())

  private def remember(store: GrantStore, id: GrantKey, lifetime: GrantLifetime) =
    store.remember(id, lifetime, exact)

  private def covers(store: GrantStore, id: GrantKey) =
    store.covers(id, Json.Obj())

  def spec = suite("GrantStore")(
    test("a session grant dies with the scope that remembered it, and an until-revoked grant does not") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _       <- ZIO.scoped(remember(store, inc, GrantLifetime.Session))
            session <- covers(store, inc)
            _       <- ZIO.scoped(remember(store, inc, GrantLifetime.UntilRevoked))
            durable <- covers(store, inc)
            _       <- store.revoke(inc)
            gone    <- covers(store, inc)
          yield assertTrue(session.isEmpty, durable.contains(GrantLifetime.UntilRevoked), gone.isEmpty)
        }
        .provide(GrantStore.memory(4))
    },
    test("a session grant held by an outer scope survives an inner scope closing") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            mid <- ZIO.scoped {
              for
                _    <- remember(store, inc, GrantLifetime.Session)
                _    <- ZIO.scoped(remember(store, inc, GrantLifetime.Session))
                held <- covers(store, inc)
              yield held
            }
            after <- covers(store, inc)
          yield assertTrue(mid.contains(GrantLifetime.Session), after.isEmpty)
        }
        .provide(GrantStore.memory(4))
    },
    test("upgrading a session grant to until-revoked keeps it after every scope that remembered it closes") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _ <- ZIO.scoped(
              remember(store, inc, GrantLifetime.Session) *>
                ZIO.scoped(remember(store, inc, GrantLifetime.UntilRevoked))
            )
            held <- covers(store, inc)
          yield assertTrue(held.contains(GrantLifetime.UntilRevoked))
        }
        .provide(GrantStore.memory(4))
    },
    test("a session remember does not downgrade an until-revoked grant") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _    <- ZIO.scoped(remember(store, inc, GrantLifetime.UntilRevoked))
            _    <- ZIO.scoped(remember(store, inc, GrantLifetime.Session))
            held <- covers(store, inc)
          yield assertTrue(held.contains(GrantLifetime.UntilRevoked))
        }
        .provide(GrantStore.memory(4))
    },
    test("a full store refuses a new grant and keeps the ones it has") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          ZIO.scoped {
            for
              _      <- remember(store, inc, GrantLifetime.Session)
              failed <- remember(store, reset, GrantLifetime.UntilRevoked).either
              held   <- covers(store, inc)
              other  <- covers(store, reset)
            yield assertTrue(
              failed == Left(GrantStoreError.Capacity(1)),
              held.contains(GrantLifetime.Session),
              other.isEmpty,
            )
          }
        }
        .provide(GrantStore.memory(1))
    },
    test("closing a session grant frees its slot") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _     <- ZIO.scoped(remember(store, inc, GrantLifetime.Session))
            _     <- ZIO.scoped(remember(store, reset, GrantLifetime.UntilRevoked))
            first <- covers(store, inc)
            held  <- covers(store, reset)
          yield assertTrue(first.isEmpty, held.contains(GrantLifetime.UntilRevoked))
        }
        .provide(GrantStore.memory(1))
    },
    test("a versioned grant snapshot round-trips, and an old array is refused") {
      val row    = StoredGrant(inc, GrantLifetime.UntilRevoked, exact)
      val raw    = GrantSnapshot.encode(Vector(row))
      val legacy =
        """[{"server":"counter","view":"ui://counter/view","tool":"inc","lifetime":"untilRevoked"}]"""
      val decoded = GrantSnapshot.decode(raw)
      val round   = decoded.flatMap(rows => GrantSnapshot.decode(GrantSnapshot.encode(rows)))
      val again   = StoredGrant(inc, GrantLifetime.Session, exact)
      assertTrue(
        decoded == Right(Vector(row)),
        round == decoded,
        raw.contains("\"version\":1"),
        GrantSnapshot.decode("") == Right(Vector.empty),
        GrantSnapshot.decode("nope") == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode("{}") == Left(GrantStoreError.Legacy),
        GrantSnapshot.decode(legacy) == Left(GrantStoreError.Legacy),
        GrantSnapshot.decode("""{"version":2,"grants":[]}""") == Left(GrantStoreError.UnsupportedVersion(2)),
        GrantSnapshot.decode(GrantSnapshot.encode(Vector(row, row))) == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(raw.replace("untilRevoked", "forever")) == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(raw.replace("counter", "")) == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(
          """{"version":1,"grants":[{"server":"counter","view":"ui://counter/view","tool":"inc","lifetime":"untilRevoked"}]}"""
        ) ==
          Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(GrantSnapshot.encode(Vector(again))) == Right(Vector(again)),
      )
    },
    test("a different pattern is a different grant, and arguments that miss the pattern are not covered") {
      FieldPath.from(Chunk("repo")) match
        case None       => ZIO.succeed(assertTrue(false))
        case Some(path) =>
          val repo = GrantPattern.Match(NonEmptyChunk.single(ArgMatcher.Eq(path, Json.Str("heddle"))))
          ZIO
            .serviceWithZIO[GrantStore] { store =>
              for
                _     <- ZIO.scoped(store.remember(inc, GrantLifetime.UntilRevoked, repo))
                hit   <- store.covers(inc, Json.Obj("repo" -> Json.Str("heddle"), "n" -> Json.Num(1)))
                miss  <- store.covers(inc, Json.Obj("repo" -> Json.Str("other")))
                other <- store.covers(reset, Json.Obj("repo" -> Json.Str("heddle")))
              yield assertTrue(hit.contains(GrantLifetime.UntilRevoked), miss.isEmpty, other.isEmpty)
            }
            .provide(GrantStore.memory(4))
    },
  ) @@ TestAspect.timeout(60.seconds)
end GrantStoreSpec
