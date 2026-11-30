package heddle.mcp

import heddle.*
import heddle.mcp.protocol.{ClientRequest, Message, ProtocolVersion, RequestId, Resource}
import heddle.mcp.transport.Http
import heddle.sse.SseCodec
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.test.*

/** Each stream element is the resource body. Subscribers hear `resources/updated`, not a host context. */
object LiveCardSpec extends ZIOSpecDefault:
  private val uri  = "ui://board/bill"
  private val page = Resource(uri, "bill", mimeType = Some("text/html"))

  private enum ProbeError:
    case MissingAnswer, MissingSession, StreamFailed

  private def server(body: Ref[String]): IO[NonEmptyChunk[McpBuildError], Mcp[Any]] =
    ZIO.fromEither(Mcp.from(Api("notes", "1")).flatMap(_.withResources(LiveCard.text(page, body).public)))

  private def readJson(mcp: Mcp[Any]): IO[ProbeError, String] =
    val msg = Message.stateless(RequestId.Num(1), ClientRequest.ReadResource(uri)).json
    mcp.handle(msg).flatMap {
      case Some(json) => ZIO.succeed(json.toJson)
      case None       => ZIO.fail(ProbeError.MissingAnswer)
    }

  def spec =
    val tests = suite("LiveCard")(
      test("each element replaces the body, and a failed stream keeps the last write") {
        for
          body <- Ref.make("loading")
          mcp  <- server(body)
          _    <- LiveCard.follow(mcp, uri, body, ZStream(1, 2))(n => s"<p>$n</p>")
          text <- body.get
          raw  <- readJson(mcp)
          boom <- LiveCard
            .follow(mcp, uri, body, ZStream(3) ++ ZStream.fail(ProbeError.StreamFailed))(n => s"<p>$n</p>")
            .either
          kept <- body.get
        yield assertTrue(
          text == "<p>2</p>",
          raw.contains("<p>2</p>"),
          !raw.contains("host-context-changed"),
          boom == Left(ProbeError.StreamFailed),
          kept == "<p>3</p>",
        )
      },
      test("a subscribed session hears resources/updated for each element") {
        ZIO.scoped {
          for
            body <- Ref.make("loading")
            mcp  <- server(body)
            init <- mcp.routes(
              Request
                .post("/mcp", Body.json(initBody))
                .withHeader(Http.ProtocolHeader, ProtocolVersion.Legacy.value)
            )
            id <- ZIO.fromOption(init.header(Http.SessionHeader)).orElseFail(ProbeError.MissingSession)
            _  <- mcp.routes(
              Request
                .post("/mcp", Body.json(subscribeBody))
                .withHeader(Http.ProtocolHeader, ProtocolVersion.Legacy.value)
                .withHeader(Http.SessionHeader, id)
            )
            stream <- mcp.routes(
              Request.get("/mcp").withHeader(Http.SessionHeader, id).withHeader("Accept", "text/event-stream")
            )
            attached <- Promise.make[Nothing, Unit]
            heard    <- SseCodec
              .stream(stream.body.toStream.tap(_ => attached.succeed(())))
              .take(2)
              .runCollect
              .forkScoped
            _      <- attached.await
            _      <- LiveCard.follow(mcp, uri, body, ZStream(1, 2))(n => s"<p>$n</p>")
            events <- heard.join
            text = events.map(_.data).mkString("\n")
          yield assertTrue(
            stream.status == Status.Ok,
            text.contains("notifications/resources/updated"),
            text.contains(uri),
            !text.contains("host-context-changed"),
            events.length == 2,
          )
        }
      },
    )
    tests @@ TestAspect.timeout(60.seconds)

  private val initBody: String =
    Json
      .Obj(
        "jsonrpc" -> Json.Str("2.0"),
        "id"      -> Json.Num(1),
        "method"  -> Json.Str("initialize"),
        "params"  -> Json.Obj(
          "protocolVersion" -> Json.Str(ProtocolVersion.Legacy.value),
          "capabilities"    -> Json.Obj(),
        ),
      )
      .toJson

  private val subscribeBody: String =
    Json
      .Obj(
        "jsonrpc" -> Json.Str("2.0"),
        "id"      -> Json.Num(2),
        "method"  -> Json.Str("resources/subscribe"),
        "params"  -> Json.Obj("uri" -> Json.Str(uri)),
      )
      .toJson
end LiveCardSpec
