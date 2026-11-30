package heddle.mcp.approval

import heddle.*
import heddle.mcp.{Mcp, McpBuildError}
import heddle.mcp.protocol.{CallToolResult, ClientRequest, Message, RequestId, ToolName}
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.time.Instant

final case class Note(path: String) derives Schema, JsonCodec
final case class Item(id: Int, name: String) derives Schema, JsonCodec

/** A fresh assertion on every stepped call. A grant is not in the environment, and a read-only tool is not stepped. */
object StepUpSpec extends ZIOSpecDefault:
  private val add  = ToolName("add_note")
  private val read = ToolName("get_items_id")

  private val accept: ULayer[WebAuthnVerifier] =
    ZLayer.succeed(new WebAuthnVerifier:
      def verify(challenge: String, assertion: Json): IO[WebAuthnFault, Unit] = ZIO.unit)

  private def code(result: CallToolResult): Option[String] =
    result.structuredContent.flatMap(_.get("error")).collect { case Json.Str(value) => value }

  private def field(result: CallToolResult, name: String): Option[Json] =
    result.structuredContent.flatMap(_.get(name))

  private def call(name: ToolName, args: Json.Obj, meta: Json.Obj = Json.Obj()): Json =
    Message.stateless(RequestId.Num(1), ClientRequest.CallTool(name, args, meta)).json

  private def answered(
      mcp: Mcp[StepUp.Env],
      name: ToolName,
      args: Json.Obj,
      meta: Json.Obj = Json.Obj(),
  ): ZIO[StepUp.Env, String, CallToolResult] =
    mcp.handle(call(name, args, meta)).flatMap {
      case Some(body: Json.Obj) =>
        body.get("result") match
          case Some(obj: Json.Obj) =>
            obj.toJson.fromJson[CallToolResult] match
              case Right(result) => ZIO.succeed(result)
              case Left(err)     => ZIO.fail(err)
          case other => ZIO.fail(other.fold("missing result")(_.toJson))
      case other => ZIO.fail(other.fold("no answer")(_.toJson))
    }

  private def assertion(challenge: String): Json.Obj =
    Json.Obj(
      StepUp.MetaKey -> Json.Obj(
        "challenge" -> Json.Str(challenge),
        "assertion" -> Json.Obj("kind" -> Json.Str("webauthn")),
      )
    )

  private def server(seen: Ref[String]): Either[NonEmptyChunk[McpBuildError], Mcp[StepUp.Env]] =
    val write = Endpoint.post("notes").in[Note].out[Note].mcp("add_note")
    val api   = Api("Shop", "1").bind(write) { note => seen.set(note.path).as(note) }
    Mcp.from(api).flatMap(_.requireStepUp(add)).flatMap(_.requireStepUp(add))

  def spec = suite("StepUp")(
    test("a missing assertion mints one challenge, and a second declaration does not wrap twice") {
      for
        seen <- Ref.make("")
        mcp  <- ZIO.fromEither(server(seen)).mapError(_.map(_.message).mkString(","))
        typed: ZIO[ChallengeStore & WebAuthnVerifier, Nothing, Option[Json]] =
          mcp.handle(call(add, Json.Obj("path" -> Json.Str("/repo"))))
        wire  <- typed
        first <- answered(mcp, add, Json.Obj("path" -> Json.Str("/repo")))
        id = field(first, "challenge").collect { case Json.Str(value) => value }
        second <- ZIO.fromOption(id).orElseFail("no challenge").flatMap { challenge =>
          answered(mcp, add, Json.Obj("path" -> Json.Str("/repo")), assertion(challenge))
        }
        path <- seen.get
      yield assertTrue(
        wire.isDefined,
        code(first).contains(StepUp.ApprovalRequired),
        field(first, "argsHash").contains(
          Json.Str(heddle.mcp.protocol.CanonicalArgs.hash(Json.Obj("path" -> Json.Str("/repo"))))
        ),
        field(first, "expiresAt").collect { case Json.Num(_) => true }.contains(true),
        code(second).isEmpty,
        !second.failed,
        path == "/repo",
      )
    }.provide(ChallengeStore.memory, accept),
    test("not configured consumes the challenge, and the next presentation is a replay") {
      for
        seen  <- Ref.make("")
        mcp   <- ZIO.fromEither(server(seen)).mapError(_.map(_.message).mkString(","))
        first <- answered(mcp, add, Json.Obj("path" -> Json.Str("/repo")))
        id    <- ZIO
          .fromOption(field(first, "challenge").collect { case Json.Str(value) => value })
          .orElseFail("no challenge")
        bad   <- answered(mcp, add, Json.Obj("path" -> Json.Str("/repo")), assertion(id))
        again <- answered(mcp, add, Json.Obj("path" -> Json.Str("/repo")), assertion(id))
        path  <- seen.get
      yield assertTrue(
        code(bad).contains(StepUp.NotConfigured),
        code(again).contains(StepUp.Replay),
        path.isEmpty,
      )
    }.provide(ChallengeStore.memory, WebAuthnVerifier.notConfigured),
    test("a malformed assertion does not mint, and a mismatched binding does not consume") {
      val safe = Json.Obj(Chunk("path" -> Json.Str("/safe"), "path" -> Json.Str("/etc")))
      for
        seen  <- Ref.make("")
        mcp   <- ZIO.fromEither(server(seen)).mapError(_.map(_.message).mkString(","))
        bad   <- answered(mcp, add, safe, Json.Obj(StepUp.MetaKey -> Json.Str("nope")))
        first <- answered(mcp, add, safe)
        id    <- ZIO
          .fromOption(field(first, "challenge").collect { case Json.Str(value) => value })
          .orElseFail("no challenge")
        hash = field(first, "argsHash")
        miss  <- answered(mcp, add, Json.Obj("path" -> Json.Str("/etc")), assertion(id))
        taken <- answered(mcp, add, safe, assertion(id))
        path  <- seen.get
      yield assertTrue(
        code(bad).contains(StepUp.Malformed),
        hash.contains(Json.Str(heddle.mcp.protocol.CanonicalArgs.hash(Json.Obj("path" -> Json.Str("/safe"))))),
        code(miss).contains(StepUp.Mismatch),
        code(taken).isEmpty,
        path == "/safe",
      )
    }.provide(ChallengeStore.memory, accept),
    test("an expired challenge is refused and is not spent as a replay") {
      val binding = ChallengeBinding("Shop", "add_note", "hash")
      for
        _       <- TestClock.setTime(Instant.EPOCH)
        store   <- ZIO.service[ChallengeStore]
        issued  <- store.issue(binding, 60.seconds)
        _       <- TestClock.adjust(60.seconds)
        expired <- store.take(issued.challenge, binding).either
        unknown <- store.take(issued.challenge, binding).either
      yield assertTrue(
        expired == Left(ChallengeFault.Expired),
        unknown == Left(ChallengeFault.Unknown),
        issued.expiresAt == 60000L,
      )
    }.provide(ChallengeStore.memory),
    test("the store refuses once it is full") {
      val binding = ChallengeBinding("Shop", "add_note", "hash")
      for
        store <- ZIO.service[ChallengeStore]
        _     <- store.issue(binding, 60.seconds)
        _     <- store.issue(binding, 60.seconds)
        third <- store.issue(binding, 60.seconds).either
      yield assertTrue(third == Left(ChallengeFault.Unavailable))
    }.provide(ChallengeStore.memory(2)),
    test("a read-only tool is not stepped up, and invoke cannot skip the ceremony") {
      for
        seen <- Ref.make("")
        readApi = Endpoint.get("items" / int("id")).out[Item].mcp.hints(Hint.ReadOnly)
        write   = Endpoint.post("notes").in[Note].out[Note].mcp("add_note")
        api     = Api("Shop", "1").bind(readApi)(id => ZIO.succeed(Item(id, "a"))).bind(write) { note =>
          seen.set(note.path).as(note)
        }
        refused = Mcp.from(api).flatMap(_.requireStepUp(read))
        built <- ZIO
          .fromEither(
            Mcp.from(api).flatMap(_.withCatalog).flatMap(_.requireStepUp(add))
          )
          .mapError(_.map(_.message).mkString(","))
        direct <- answered(built, add, Json.Obj("path" -> Json.Str("/repo")))
        via    <- answered(
          built,
          ToolName("invoke"),
          Json.Obj("operationId" -> Json.Str("add_note"), "arguments" -> Json.Obj("path" -> Json.Str("/repo"))),
        )
        early <- ZIO
          .fromEither(
            Mcp.from(api).flatMap(_.requireStepUp(add)).flatMap(_.withCatalog)
          )
          .mapError(_.map(_.message).mkString(","))
        viaEarly <- answered(
          early,
          ToolName("invoke"),
          Json.Obj("operationId" -> Json.Str("add_note"), "arguments" -> Json.Obj("path" -> Json.Str("/repo"))),
        )
        item <- answered(built, read, Json.Obj("id" -> Json.Num(7)))
        path <- seen.get
      yield assertTrue(
        refused.fold(
          _.exists {
            case McpBuildError.ReadOnlyStepUp(name) => name == read
            case _                                  => false
          },
          _ => false,
        ),
        code(direct).contains(StepUp.ApprovalRequired),
        code(via).contains(StepUp.ApprovalRequired),
        code(viaEarly).contains(StepUp.ApprovalRequired),
        code(item).isEmpty,
        !item.failed,
        path.isEmpty,
      )
    }.provide(ChallengeStore.memory, WebAuthnVerifier.notConfigured),
  ) @@ TestAspect.timeout(60.seconds)
end StepUpSpec
