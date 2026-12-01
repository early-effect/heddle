package heddle.mcp.apps.host

import heddle.mcp.apps.UiUri
import heddle.mcp.protocol.ToolName
import zio.*
import zio.json.ast.Json
import zio.test.*

/** What the memory remembers: allow-for-session and allow-until-revoked, per server, view, and tool. */
object ConsentMemorySpec extends ZIOSpecDefault:
  private val servers  = Gen.elements(ServerName("counter"), ServerName("seats"))
  private val views    = Gen.elements(UiUri("ui://counter/view"), UiUri("ui://seats/view"))
  private val tools    = Gen.elements(ToolName("inc"), ToolName("reset"))
  private val requests =
    (servers <*> views <*> tools).map((s, v, t) => ConsentRequest(s, v, t, Json.Obj()))
  private val outcomes = Gen.fromIterable(ConsentOutcome.values)

  /** An `ask` that answers `outcome` and counts how often it was asked. */
  private def asking(outcome: ConsentOutcome): UIO[(ConsentRequest => UIO[ConsentAnswer], Ref[Int])] =
    Ref.make(0).map(n => ((_: ConsentRequest) => n.update(_ + 1).as(ConsentAnswer(outcome)), n))

  def spec = suite("ConsentMemory")(
    test("the same canonical arguments are allowed without asking again") {
      val request = ConsentRequest(
        ServerName("counter"),
        UiUri("ui://counter/view"),
        ToolName("inc"),
        Json.Obj("n" -> Json.Num(1), "repo" -> Json.Str("heddle")),
      )
      val again = request.copy(arguments = Json.Obj("repo" -> Json.Str("heddle"), "n" -> Json.Num(1.0)))
      ZIO.scoped {
        for
          memory       <- ConsentMemory.make
          (ask, times) <- asking(ConsentOutcome.AllowForSession)
          gate = memory.gate(ask)
          first  <- gate.decide(request)
          second <- gate.decide(again)
          n      <- times.get
        yield assertTrue(first == ConsentOutcome.AllowForSession, second == ConsentOutcome.AllowForSession, n == 1)
      }
    },
    test("different arguments are asked again") {
      check(requests) { request =>
        ZIO.scoped {
          for
            memory       <- ConsentMemory.make
            (ask, times) <- asking(ConsentOutcome.AllowForSession)
            gate = memory.gate(ask)
            first  <- gate.decide(request)
            second <- gate.decide(request.copy(arguments = Json.Obj("n" -> Json.Num(2))))
            n      <- times.get
          yield assertTrue(first == ConsentOutcome.AllowForSession, second == ConsentOutcome.AllowForSession, n == 2)
        }
      }
    },
    test("an answer with no lifetime is not remembered: the next call asks again") {
      checkAll(outcomes.filter(_.lifetime.isEmpty)) { outcome =>
        check(requests) { request =>
          ZIO.scoped {
            for
              memory       <- ConsentMemory.make
              (ask, times) <- asking(outcome)
              gate = memory.gate(ask)
              _ <- gate.decide(request)
              _ <- gate.decide(request)
              n <- times.get
            yield assertTrue(n == 2)
          }
        }
      }
    },
    test("what is remembered is that server, view, tool, and exact arguments") {
      check(requests, requests) { (allowed, other) =>
        ZIO.scoped {
          for
            memory        <- ConsentMemory.make
            (ask, _)      <- asking(ConsentOutcome.AllowForSession)
            (never, asks) <- asking(ConsentOutcome.Rejected)
            _             <- memory.gate(ask).decide(allowed)
            answer        <- memory.gate(never).decide(other)
            n             <- asks.get
            same = (allowed.server, allowed.view, allowed.tool) == (other.server, other.view, other.tool)
          yield assertTrue(
            answer == (if same then ConsentOutcome.AllowForSession else ConsentOutcome.Rejected),
            n == (if same then 0 else 1),
          )
        }
      }
    },
    test("gates that share a memory share what the user allowed, and each asks through its own dialog") {
      check(requests) { request =>
        ZIO.scoped {
          for
            memory              <- ConsentMemory.make
            (here, askedHere)   <- asking(ConsentOutcome.AllowForSession)
            (there, askedThere) <- asking(ConsentOutcome.Rejected)
            _                   <- memory.gate(here).decide(request)
            answer              <- memory.gate(there).decide(request)
            a                   <- askedHere.get
            b                   <- askedThere.get
          yield assertTrue(answer == ConsentOutcome.AllowForSession, a == 1, b == 0)
        }
      }
    },
    test("allow until revoked is remembered, and revoke makes the next call ask again") {
      check(requests) { request =>
        ZIO.scoped {
          for
            memory       <- ConsentMemory.make
            (ask, times) <- asking(ConsentOutcome.AllowUntilRevoked)
            gate = memory.gate(ask)
            first  <- gate.decide(request)
            second <- gate.decide(request)
            _      <- gate.revoke(request.server, request.view, request.tool)
            _      <- gate.decide(request)
            n      <- times.get
          yield assertTrue(
            first == ConsentOutcome.AllowUntilRevoked,
            second == ConsentOutcome.AllowUntilRevoked,
            n == 2,
          )
        }
      }
    },
    test("a grant already held is returned as it was stored, and the dialog is not asked again") {
      check(requests) { request =>
        ZIO.scoped {
          for
            memory             <- ConsentMemory.make
            (firstAsk, firstN) <- asking(ConsentOutcome.AllowForSession)
            (laterAsk, laterN) <- asking(ConsentOutcome.AllowUntilRevoked)
            first              <- memory.gate(firstAsk).decide(request)
            second             <- memory.gate(laterAsk).decide(request)
            a                  <- firstN.get
            b                  <- laterN.get
          yield assertTrue(
            first == ConsentOutcome.AllowForSession,
            second == ConsentOutcome.AllowForSession,
            a == 1,
            b == 0,
          )
        }
      }
    },
    test("revoke on one gate makes every gate that shares the memory ask again") {
      check(requests) { request =>
        ZIO.scoped {
          for
            memory       <- ConsentMemory.make
            (ask, times) <- asking(ConsentOutcome.AllowUntilRevoked)
            gate  = memory.gate(ask)
            other = memory.gate(ask)
            _ <- gate.decide(request)
            _ <- gate.revoke(request.server, request.view, request.tool)
            _ <- other.decide(request)
            n <- times.get
          yield assertTrue(n == 2)
        }
      }
    },
    test("a pattern is stored only when it admits the call, and a later call must satisfy it") {
      val request = ConsentRequest(
        ServerName("counter"),
        UiUri("ui://counter/view"),
        ToolName("inc"),
        Json.Obj("repo" -> Json.Str("heddle")),
      )
      val wider = request.copy(arguments = Json.Obj("n" -> Json.Num(2), "repo" -> Json.Str("heddle")))
      val other = request.copy(arguments = Json.Obj("repo" -> Json.Str("other")))
      FieldPath.from(Chunk("repo")) match
        case None       => ZIO.succeed(assertTrue(false))
        case Some(path) =>
          val admitted = GrantPattern.Match(NonEmptyChunk.single(ArgMatcher.Eq(path, Json.Str("heddle"))))
          val refused  = GrantPattern.Match(NonEmptyChunk.single(ArgMatcher.Eq(path, Json.Str("nope"))))
          ZIO.scoped {
            for
              memory <- ConsentMemory.make
              asks   <- Ref.make(0)
              ask = (_: ConsentRequest) =>
                asks.updateAndGet(_ + 1).map {
                  case 1 => ConsentAnswer(ConsentOutcome.AllowForSession, Some(refused))
                  case _ => ConsentAnswer(ConsentOutcome.AllowForSession, Some(admitted))
                }
              gate = memory.gate(ask)
              first  <- gate.decide(request)
              second <- gate.decide(request)
              third  <- gate.decide(wider)
              fourth <- gate.decide(other)
              n      <- asks.get
            yield assertTrue(
              first == ConsentOutcome.AllowForSession,
              second == ConsentOutcome.AllowForSession,
              third == ConsentOutcome.AllowForSession,
              fourth == ConsentOutcome.AllowForSession,
              n == 3,
            )
          }
    },
    test("a store at capacity does not stick a new grant") {
      val first  = ConsentRequest(ServerName("counter"), UiUri("ui://counter/view"), ToolName("inc"), Json.Obj())
      val second = first.copy(tool = ToolName("reset"))
      for
        asks <- Ref.make(0)
        ask = (_: ConsentRequest) => asks.update(_ + 1).as(ConsentOutcome.AllowUntilRevoked)
        result <- (
          for
            gate <- ZIO.service[ConsentGate]
            _    <- gate.decide(first)
            _    <- gate.decide(second)
            _    <- gate.decide(second)
            _    <- gate.decide(first)
            n    <- asks.get
          yield n
        ).provide(ConsentGate.remembering(ask, GrantStore.memory(1)))
      yield assertTrue(result == 3)
    },
  ) @@ TestAspect.timeout(60.seconds)
end ConsentMemorySpec
