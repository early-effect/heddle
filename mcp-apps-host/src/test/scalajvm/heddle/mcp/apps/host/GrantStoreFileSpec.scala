package heddle.mcp.apps.host

import heddle.mcp.apps.UiUri
import heddle.mcp.protocol.ToolName
import zio.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** A file keeps until-revoked grants across a restart and drops session grants, because their scope is gone. */
object GrantStoreFileSpec extends ZIOSpecDefault:
  private val view = UiUri("ui://counter/view")

  private inline def key(inline tool: String): GrantKey =
    GrantKey(ServerName("counter"), view, ToolName(tool))

  private val inc   = key("inc")
  private val reset = key("reset")
  private val hop   = key("hop")

  private val request =
    ConsentRequest(ServerName("counter"), view, ToolName("inc"), Json.Obj())

  def spec = suite("GrantStore file")(
    test("allow until revoked survives a new file layer, and allow for session does not") {
      withFile { path =>
        val session                                             = request.copy(tool = ToolName("reset"))
        def open(outcome: ConsentOutcome, call: ConsentRequest) =
          ZIO
            .serviceWithZIO[ConsentGate](_.decide(call))
            .provide(ConsentGate.remembering(_ => ZIO.succeed(outcome), GrantStore.file(path)))
        for
          _     <- open(ConsentOutcome.AllowUntilRevoked, request)
          _     <- open(ConsentOutcome.AllowForSession, session)
          asks  <- Ref.make(0)
          again <- (
            for
              gate    <- ZIO.service[ConsentGate]
              durable <- gate.decide(request)
              fresh   <- gate.decide(session)
              n       <- asks.get
            yield (durable, fresh, n)
          ).provide(
            ConsentGate.remembering(
              (_: ConsentRequest) => asks.update(_ + 1).as(ConsentOutcome.Rejected),
              GrantStore.file(path),
            )
          )
        yield assertTrue(
          again._1 == ConsentOutcome.AllowUntilRevoked,
          again._2 == ConsentOutcome.Rejected,
          again._3 == 1,
        )
      }
    },
    test("revoke removes an until-revoked grant from the file") {
      withFile { path =>
        val layer = ConsentGate.remembering(_ => ZIO.succeed(ConsentOutcome.AllowUntilRevoked), GrantStore.file(path))
        for
          _ <- ZIO
            .serviceWithZIO[ConsentGate] { gate =>
              gate.decide(request) *> gate.revoke(request.server, request.view, request.tool)
            }
            .provide(layer)
          asks <- Ref.make(0)
          n    <- ZIO
            .serviceWithZIO[ConsentGate](_.decide(request) *> asks.get)
            .provide(
              ConsentGate.remembering(
                (_: ConsentRequest) => asks.update(_ + 1).as(ConsentOutcome.Rejected),
                GrantStore.file(path),
              )
            )
        yield assertTrue(n == 1)
      }
    },
    test("a file over capacity keeps the newest until-revoked grants and drops session rows") {
      withFile { path =>
        val rows = Vector(
          StoredGrant(inc, GrantLifetime.Session, GrantPattern.exact(Json.Obj())),
          StoredGrant(reset, GrantLifetime.UntilRevoked, GrantPattern.exact(Json.Obj())),
          StoredGrant(hop, GrantLifetime.UntilRevoked, GrantPattern.exact(Json.Obj())),
        )
        for
          _    <- write(path, GrantSnapshot.encode(rows))
          held <- ZIO
            .serviceWithZIO[GrantStore] { store =>
              for
                session <- store.covers(inc, Json.Obj())
                older   <- store.covers(reset, Json.Obj())
                newer   <- store.covers(hop, Json.Obj())
                raw     <- ZIO.attempt(Files.readString(Path.of(path)))
              yield (session, older, newer, GrantSnapshot.decode(raw))
            }
            .provide(GrantStore.file(path, 1))
        yield assertTrue(
          held._1.isEmpty,
          held._2.isEmpty,
          held._3.contains(GrantLifetime.UntilRevoked),
          held._4 == Right(Vector(StoredGrant(hop, GrantLifetime.UntilRevoked, GrantPattern.exact(Json.Obj())))),
        )
      }
    },
    test("a file that is not a grant snapshot fails the layer") {
      withFile { path =>
        for
          _      <- write(path, "nope")
          opened <- ZIO.service[GrantStore].provide(GrantStore.file(path, 4)).either
        yield assertTrue(opened == Left(GrantStoreError.Undecodable))
      }
    },
    test("an old grant array is refused, and a later version is refused") {
      withFile { path =>
        val legacy =
          """[{"server":"counter","view":"ui://counter/view","tool":"inc","lifetime":"untilRevoked"}]"""
        for
          _     <- write(path, legacy)
          old   <- ZIO.service[GrantStore].provide(GrantStore.file(path, 4)).either
          _     <- write(path, """{"version":2,"grants":[]}""")
          newer <- ZIO.service[GrantStore].provide(GrantStore.file(path, 4)).either
        yield assertTrue(
          old == Left(GrantStoreError.Legacy),
          newer == Left(GrantStoreError.UnsupportedVersion(2)),
        )
      }
    },
  ) @@ TestAspect.timeout(60.seconds)

  private def write(path: String, text: String): Task[Unit] =
    ZIO.attempt {
      val file = Path.of(path)
      Option(file.getParent).foreach(parent => Files.createDirectories(parent))
      Files.writeString(file, text)
    }.unit

  private def withFile[R, E, A](use: String => ZIO[R, E, A]): ZIO[R, E | Throwable, A] =
    ZIO.scoped {
      ZIO
        .acquireRelease(ZIO.attempt {
          val root = Path.of("target")
          Files.createDirectories(root)
          Files.createTempDirectory(root, "heddle-grants")
        })(deleteTree)
        .flatMap { dir =>
          use(dir.resolve("nested").resolve("grants.json").toString)
        }
    }

  private def deleteTree(path: Path): UIO[Unit] =
    ZIO
      .scoped {
        ZIO
          .acquireRelease(ZIO.attempt(Files.walk(path)))(walk => ZIO.attempt(walk.close()).ignore)
          .flatMap(walk => ZIO.succeed(walk.iterator.asScala.toList))
      }
      .flatMap { paths =>
        ZIO.foreachDiscard(paths.sortBy(_.getNameCount).reverse)(file => ZIO.attempt(Files.deleteIfExists(file)).ignore)
      }
      .ignore
end GrantStoreFileSpec
