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
  private def asking(outcome: ConsentOutcome): UIO[(ConsentRequest => UIO[ConsentOutcome], Ref[Int])] =
    Ref.make(0).map(n => ((_: ConsentRequest) => n.update(_ + 1).as(outcome), n))

  def spec = suite("ConsentMemory")(
    test("once the user allows a call for the session, the same call is allowed without asking again") {
      check(requests) { request =>
        ZIO.scoped {
          for
            memory       <- ConsentMemory.make
            (ask, times) <- asking(ConsentOutcome.AllowForSession)
            gate = memory.gate(ask)
            first  <- gate.decide(request)
            second <- gate.decide(request.copy(arguments = Json.Obj("n" -> Json.Num(2))))
            n      <- times.get
          yield assertTrue(first == ConsentOutcome.AllowForSession, second == ConsentOutcome.AllowForSession, n == 1)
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
    test("what is remembered is that server, view, and tool, and nothing else") {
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
            second <- gate.decide(request.copy(arguments = Json.Obj("n" -> Json.Num(2))))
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
