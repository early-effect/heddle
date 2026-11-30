package heddle.mcp

import heddle.*
import heddle.mcp.protocol.{ClientRequest, Message, ProtocolVersion, RequestId, Resource}
import heddle.mcp.transport.Http
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.net.Socket
import java.nio.charset.StandardCharsets

object ResourceDisconnectSpec extends ZIOSpecDefault:
  private enum ProbeError:
    case Io(cause: Throwable)
    case MissingSession
    case IncompleteHeartbeat

  private def socket(port: Int): ZIO[Scope, ProbeError, Socket] =
    ZIO.acquireRelease(ZIO.attemptBlocking(Socket("127.0.0.1", port)).mapError(ProbeError.Io(_)))(close)

  private def close(peer: Socket): UIO[Unit] =
    ZIO.attempt(peer.close()).mapError(ProbeError.Io(_)).ignore

  private def initialHeartbeat(peer: Socket, session: String): IO[ProbeError, Unit] =
    val request =
      s"GET /mcp HTTP/1.1\r\nHost: localhost\r\nAccept: text/event-stream\r\n${Http.SessionHeader}: $session\r\nConnection: close\r\n\r\n"
    val send = ZIO
      .attemptBlocking {
        peer.getOutputStream.write(request.getBytes(StandardCharsets.US_ASCII))
        peer.getOutputStream.flush()
      }
      .mapError(ProbeError.Io(_))
    def read(bytes: String): IO[ProbeError, Unit] =
      if bytes.endsWith(": ping\n\n") then ZIO.unit
      else if bytes.length >= 65536 then ZIO.fail(ProbeError.IncompleteHeartbeat)
      else
        ZIO.attemptBlockingCancelable(peer.getInputStream.read())(close(peer)).mapError(ProbeError.Io(_)).flatMap {
          case -1    => ZIO.fail(ProbeError.IncompleteHeartbeat)
          case value => read(bytes + value.toChar)
        }
    send *> read("")

  def spec =
    val tests = suite("resource socket disconnect")(
      test("an idle GET reset releases its lease and reconnect keeps only the session"):
        ZIO.scoped {
          for
            released <- Promise.make[Nothing, Unit]
            resource = ServedResource.text(Resource("notes://board", "board"), "[]").public.onSubscribe { _ =>
              ZIO.acquireRelease(ZIO.unit)(_ => released.succeed(())).unit
            }
            mcp         <- ZIO.fromEither(Mcp.from(Api("notes", "1")).flatMap(_.withResources(resource)))
            initialized <- mcp.routes(
              Request.post(
                "/mcp",
                Body.json(
                  Message
                    .request(RequestId.Num(1), ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None))
                    .json
                    .toJson
                ),
              )
            )
            id <- ZIO.fromOption(initialized.header(Http.SessionHeader)).orElseFail(ProbeError.MissingSession)
            _  <- mcp.routes(
              Request
                .post(
                  "/mcp",
                  Body.json(
                    Message.request(RequestId.Num(2), ClientRequest.SubscribeResource("notes://board")).json.toJson
                  ),
                )
                .withHeader(Http.SessionHeader, id)
            )
            ended <- Promise.make[Nothing, Unit]
            routes = Routes.fromHandler(Handler { request =>
              mcp.routes(request).map { response =>
                if request.method == Method.GET then
                  response
                    .withBody(Body.stream(response.body.toStream.ensuring(ended.succeed(())), response.body.mediaType))
                else response
              }
            })
            server    <- Server.install(routes, LiveServer.local)
            port      <- server.port
            peer      <- socket(port)
            _         <- initialHeartbeat(peer, id)
            before    <- mcp.listeners(id)
            _         <- ZIO.attempt(peer.setSoLinger(true, 0)).mapError(ProbeError.Io(_)) *> close(peer)
            _         <- ended.await *> released.await
            after     <- mcp.listeners(id)
            reconnect <- mcp.routes(
              Request.get("/mcp").withHeader(Http.SessionHeader, id).withHeader("Accept", "text/event-stream")
            )
            events <- ZIO.scoped {
              for
                ready <- Promise.make[Nothing, Unit]
                heard <- heddle.sse.SseCodec
                  .stream(reconnect.body.toStream.tap(_ => ready.succeed(())))
                  .takeUntil(_.data.contains("notifications/tools/list_changed"))
                  .runCollect
                  .forkScoped
                _        <- ready.await
                _        <- mcp.resourceUpdated("notes://board") *> mcp.toolsChanged
                received <- heard.join
              yield received
            }
          yield assertTrue(
            before == 1,
            after == 0,
            reconnect.status == Status.Ok,
            events.size == 1,
            events.forall(_.data.contains("notifications/tools/list_changed")),
          )
        }
    )
    tests @@ TestAspect.withLiveClock @@ TestAspect.timeout(60.seconds)
end ResourceDisconnectSpec
