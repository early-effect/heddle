package heddle.mcp.apps.host

import heddle.mcp.apps.UiUri
import heddle.mcp.protocol.ToolName
import zio.*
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

  def spec = suite("GrantStore")(
    test("a session grant dies with the scope that remembered it, and an until-revoked grant does not") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _       <- ZIO.scoped(store.remember(inc, GrantLifetime.Session))
            session <- store.held(inc)
            _       <- ZIO.scoped(store.remember(inc, GrantLifetime.UntilRevoked))
            durable <- store.held(inc)
            _       <- store.revoke(inc)
            gone    <- store.held(inc)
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
                _    <- store.remember(inc, GrantLifetime.Session)
                _    <- ZIO.scoped(store.remember(inc, GrantLifetime.Session))
                held <- store.held(inc)
              yield held
            }
            after <- store.held(inc)
          yield assertTrue(mid.contains(GrantLifetime.Session), after.isEmpty)
        }
        .provide(GrantStore.memory(4))
    },
    test("upgrading a session grant to until-revoked keeps it after every scope that remembered it closes") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _ <- ZIO.scoped(
              store.remember(inc, GrantLifetime.Session) *> ZIO.scoped(store.remember(inc, GrantLifetime.UntilRevoked))
            )
            held <- store.held(inc)
          yield assertTrue(held.contains(GrantLifetime.UntilRevoked))
        }
        .provide(GrantStore.memory(4))
    },
    test("a session remember does not downgrade an until-revoked grant") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          for
            _    <- ZIO.scoped(store.remember(inc, GrantLifetime.UntilRevoked))
            _    <- ZIO.scoped(store.remember(inc, GrantLifetime.Session))
            held <- store.held(inc)
          yield assertTrue(held.contains(GrantLifetime.UntilRevoked))
        }
        .provide(GrantStore.memory(4))
    },
    test("a full store refuses a new grant and keeps the ones it has") {
      ZIO
        .serviceWithZIO[GrantStore] { store =>
          ZIO.scoped {
            for
              _      <- store.remember(inc, GrantLifetime.Session)
              failed <- store.remember(reset, GrantLifetime.UntilRevoked).either
              held   <- store.held(inc)
              other  <- store.held(reset)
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
            _     <- ZIO.scoped(store.remember(inc, GrantLifetime.Session))
            _     <- ZIO.scoped(store.remember(reset, GrantLifetime.UntilRevoked))
            first <- store.held(inc)
            held  <- store.held(reset)
          yield assertTrue(first.isEmpty, held.contains(GrantLifetime.UntilRevoked))
        }
        .provide(GrantStore.memory(1))
    },
    test("a grant snapshot round-trips, and a snapshot that is not grants does not") {
      val row = StoredGrant(inc, GrantLifetime.UntilRevoked)
      val raw =
        """[{"server":"counter","view":"ui://counter/view","tool":"inc","lifetime":"untilRevoked"}]"""
      val decoded = GrantSnapshot.decode(raw)
      val round   = decoded.flatMap(rows => GrantSnapshot.decode(GrantSnapshot.encode(rows)))
      val again   = StoredGrant(inc, GrantLifetime.Session)
      assertTrue(
        decoded == Right(Vector(row)),
        round == decoded,
        GrantSnapshot.decode("") == Right(Vector.empty),
        GrantSnapshot.decode("nope") == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode("{}") == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(GrantSnapshot.encode(Vector(row, row))) == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(raw.replace("untilRevoked", "forever")) == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(raw.replace("counter", "")) == Left(GrantStoreError.Undecodable),
        GrantSnapshot.decode(GrantSnapshot.encode(Vector(again))) == Right(Vector(again)),
      )
    },
  ) @@ TestAspect.timeout(60.seconds)
end GrantStoreSpec
