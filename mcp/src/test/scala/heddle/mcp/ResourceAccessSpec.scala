package heddle.mcp

import heddle.*
import heddle.mcp.events.WebhookTransport
import heddle.mcp.protocol.{
  Cancelled,
  ClientRequest,
  Message,
  ProtocolVersion,
  RequestId,
  Resource,
  ResourceContents,
  RpcError,
}
import heddle.mcp.transport.Http
import heddle.route.Routes
import heddle.sse.SseCodec
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object ResourceAccessSpec extends ZIOSpecDefault:
  private val uri   = "notes://private"
  private val page  = Resource(uri, "private")
  private val alice = SessionOwner("alice")
  private val bob   = SessionOwner("bob")
  private val all   = ResourceOperation.values.toSet
  private final case class Caller(owner: Option[SessionOwner], operations: Set[ResourceOperation])
  private enum ProbeError:
    case MissingSession

  private def routes(mcp: Mcp[Caller], caller: Caller): Routes[Any, Nothing] =
    mcp.routes.provided[Caller, Any](_ => ZIO.succeed(caller))

  private def post(request: ClientRequest, id: Option[String] = None, modern: Boolean = false): Request =
    val message =
      if modern then Message.stateless(RequestId.Num(2), request) else Message.request(RequestId.Num(2), request)
    val base    = Request.post("/mcp", Body.json(message.json.toJson)).withHeader("Proof", "current")
    val session = id.fold(base)(base.withHeader(Http.SessionHeader, _))
    if modern then
      session
        .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value)
        .withHeader(Http.MethodHeader, request.method)
    else session

  private def initialize(route: Routes[Any, Nothing]): IO[ProbeError, String] =
    route(post(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None))).flatMap { response =>
      ZIO.fromOption(response.header(Http.SessionHeader)).orElseFail(ProbeError.MissingSession)
    }

  private def protocolForbidden(response: Response): Boolean =
    response.status == Status.Ok && response.body.text.flatMap(_.fromJson[Json].toOption).exists { json =>
      Message.decode(json) == Right(Message.Error(Some(RequestId.Num(2)), RpcError.Forbidden(None)))
    }

  private def forbidden(response: Response): Boolean =
    response.status == Status.Forbidden && response.body.text.contains("") &&
      response.header(Http.SessionHeader).isEmpty

  private def protectedServer(resource: ServedResource[Caller]): IO[NonEmptyChunk[McpBuildError], Mcp[Caller]] =
    ZIO.fromEither(Mcp.from(Api("resources", "1")).flatMap(_.withResources(resource))).map {
      _.withSessionOwner(_ =>
        ZIO.serviceWithZIO[Caller] { caller =>
          ZIO.fromOption(caller.owner).orElseFail(ResourceAccessError.Forbidden("identity required"))
        }
      )
    }

  def spec =
    val tests = suite("resource access")(
      test("plain content is closed for read, subscribe, and unsubscribe without running the reader or allocator") {
        for
          reads       <- Ref.make(0)
          allocations <- Ref.make(0)
          served = ServedResource(page, _ => reads.update(_ + 1).as(Chunk.empty[ResourceContents]))
            .onSubscribe(_ => allocations.update(_ + 1))
          mcp       <- ZIO.fromEither(Mcp.from(Api("closed", "1")).flatMap(_.withResources(served)))
          id        <- initialize(mcp.routes)
          read      <- mcp.routes(post(ClientRequest.ReadResource(uri), Some(id)))
          sub       <- mcp.routes(post(ClientRequest.SubscribeResource(uri), Some(id)))
          unsub     <- mcp.routes(post(ClientRequest.UnsubscribeResource(uri), Some(id)))
          listed    <- mcp.routes(post(ClientRequest.ListResources(None), Some(id)))
          readCount <- reads.get
          allocated <- allocations.get
        yield assertTrue(
          protocolForbidden(read),
          protocolForbidden(sub),
          protocolForbidden(unsub),
          readCount == 0,
          allocated == 0,
          listed.body.text.exists(_.contains(uri)),
        )
      },
      test("provided principal, current headers and session reach every gate, duplicate admission is still gated") {
        for
          reads    <- Ref.make(0)
          acquired <- Ref.make(0)
          released <- Ref.make(0)
          seen     <- Ref.make(Chunk.empty[ResourceOperation])
          served = ServedResource(
            page,
            request =>
              reads
                .update(_ + 1)
                .as(Chunk(ResourceContents.Text(uri, None, request.sessionId.getOrElse("missing"), None))),
          )
            .authorize { (request, operation) =>
              ZIO.serviceWithZIO[Caller] { caller =>
                seen.update(_ :+ operation) *>
                  ZIO
                    .fail(ResourceAccessError.Forbidden("not allowed"))
                    .unless(
                      caller.operations.contains(operation) && request.owner == caller.owner &&
                        request.headers.get("Proof").contains("current") && request.sessionId.isDefined
                    )
                    .unit
              }
            }
            .onSubscribe(_ => ZIO.acquireRelease(acquired.update(_ + 1))(_ => released.update(_ + 1)))
          mcp <- protectedServer(served)
          allowed = routes(mcp, Caller(Some(alice), all))
          denied  = routes(mcp, Caller(Some(alice), Set.empty))
          id            <- initialize(allowed)
          _             <- allowed(post(ClientRequest.SubscribeResource(uri), Some(id)))
          _             <- allowed(post(ClientRequest.SubscribeResource(uri), Some(id)))
          denyDuplicate <- denied(post(ClientRequest.SubscribeResource(uri), Some(id)))
          denyRead      <- denied(post(ClientRequest.ReadResource(uri), Some(id)))
          before        <- reads.get
          read          <- allowed(post(ClientRequest.ReadResource(uri), Some(id)))
          denyUnsub     <- denied(post(ClientRequest.UnsubscribeResource(uri), Some(id)))
          retained      <- released.get
          _             <- allowed(post(ClientRequest.UnsubscribeResource(uri), Some(id)))
          unsubscribed  <- released.get
          _             <- allowed(post(ClientRequest.SubscribeResource(uri), Some(id)))
          _             <- allowed(Request.get("/mcp").copy(method = Method.DELETE).withHeader(Http.SessionHeader, id))
          missing       <- routes(mcp, Caller(None, all))(
            post(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None))
          )
          count <- acquired.get
          freed <- released.get
          gates <- seen.get
        yield assertTrue(
          protocolForbidden(denyDuplicate),
          protocolForbidden(denyRead),
          protocolForbidden(denyUnsub),
          forbidden(missing),
          missing.header(Http.SessionHeader).isEmpty,
          before == 0,
          read.body.text.exists(_.contains(id)),
          retained == 0,
          unsubscribed == 1,
          count == 2,
          freed == 2,
          gates.count(_ == ResourceOperation.Subscribe) == 4,
          gates.count(_ == ResourceOperation.Read) == 2,
          gates.count(_ == ResourceOperation.Unsubscribe) == 2,
        )
      },
      test("forged owners cannot GET, DELETE, POST, cancel, or bypass ownership with current protocol headers") {
        ZIO.scoped {
          for
            started <- Promise.make[Nothing, Unit]
            stopped <- Promise.make[Nothing, Unit]
            base    <- protectedServer(ServedResource.text(page, "secret").public)
            mcp     <- ZIO.fromEither(
              base.tool[String]("wait")(_ =>
                (started.succeed(()) *> ZIO.never).onInterrupt(stopped.succeed(())).as("done")
              )
            )
            allowed = routes(mcp, Caller(Some(alice), all))
            forged  = routes(mcp, Caller(Some(bob), all))
            id      <- initialize(allowed)
            ping    <- allowed(post(ClientRequest.Ping, Some(id)))
            running <- allowed(
              post(
                ClientRequest.CallTool(heddle.mcp.protocol.ToolName("wait"), Json.Obj("value" -> Json.Str("x"))),
                Some(id),
              )
            ).forkScoped
            _   <- started.await
            get <- forged(
              Request.get("/mcp").withHeader(Http.SessionHeader, id).withHeader("Accept", "text/event-stream")
            )
            delete <- forged(Request.get("/mcp").copy(method = Method.DELETE).withHeader(Http.SessionHeader, id))
            legacy <- forged(post(ClientRequest.Ping, Some(id)))
            modern <- forged(post(ClientRequest.Ping, Some(id), modern = true))
            cancelRequest = Request
              .post("/mcp", Body.json(Cancelled(RequestId.Num(2), None).message.json.toJson))
              .withHeader(Http.SessionHeader, id)
              .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value)
            cancel <- forged(cancelRequest)
            alive  <- stopped.poll
            _      <- allowed(cancelRequest)
            _      <- stopped.await
            _      <- running.join
          yield assertTrue(
            forbidden(get),
            forbidden(delete),
            forbidden(legacy),
            forbidden(modern),
            forbidden(cancel),
            alive.isEmpty,
            ping.status == Status.Ok,
          )
        }
      },
      test("owner updates isolate the same URI, and public broadcasts cannot publish protected subscriptions") {
        ZIO.scoped {
          for
            base <- protectedServer(ServedResource.text(page, "secret").public.authorize((_, _) => ZIO.unit))
            mcp  <- ZIO.fromEither(
              base.withResources(
                ServedResource
                  .text(Resource("notes://public", "public"), "public")
                  .authorize((_, _) => ZIO.fail(ResourceAccessError.Forbidden("replaced policy")))
                  .public
              )
            )
            a = routes(mcp, Caller(Some(alice), all))
            b = routes(mcp, Caller(Some(bob), all))
            aid <- initialize(a)
            bid <- initialize(b)
            _   <- ZIO.foreachDiscard(List((a, aid), (b, bid))) { (route, id) =>
              route(post(ClientRequest.SubscribeResource(uri), Some(id))) *>
                route(post(ClientRequest.SubscribeResource("notes://public"), Some(id)))
            }
            ar <- a(Request.get("/mcp").withHeader(Http.SessionHeader, aid).withHeader("Accept", "text/event-stream"))
            br <- b(Request.get("/mcp").withHeader(Http.SessionHeader, bid).withHeader("Accept", "text/event-stream"))
            attachedA <- Promise.make[Nothing, Unit]
            attachedB <- Promise.make[Nothing, Unit]
            heardA    <- SseCodec
              .stream(ar.body.toStream.tap(_ => attachedA.succeed(())))
              .takeUntil(_.data.contains("notifications/tools/list_changed"))
              .runCollect
              .forkScoped
            heardB <- SseCodec
              .stream(br.body.toStream.tap(_ => attachedB.succeed(())))
              .takeUntil(_.data.contains("notifications/tools/list_changed"))
              .runCollect
              .forkScoped
            _       <- attachedA.await *> attachedB.await
            _       <- mcp.resourceUpdated(alice, uri)
            _       <- mcp.resourceUpdated(uri)
            _       <- mcp.resourceUpdated("notes://public")
            _       <- mcp.toolsChanged
            eventsA <- heardA.join
            eventsB <- heardB.join
          yield assertTrue(
            eventsA.count(_.data.contains(uri)) == 1,
            eventsB.forall(!_.data.contains(uri)),
            eventsA.count(_.data.contains("notes://public")) == 1,
            eventsB.count(_.data.contains("notes://public")) == 1,
          )
        }
      },
      test("native tool, catalog, event, principal, and resource builders preserve owner authorization") {
        for
          base <- ZIO.fromEither(Mcp.from(Api("composition", "1")))
          owned = base.withSessionOwner(_ => ZIO.fail(ResourceAccessError.Forbidden("verified identity missing")))
          native  <- ZIO.fromEither(owned.tool[String]("echo")(value => ZIO.succeed(value)))
          catalog <- ZIO.fromEither(native.withCatalog)
          event   <- ZIO.fromEither(catalog.event[String, String]("changed").poll((input, data) => input == data))
          principal = event.principal(_ => ZIO.none)
          complete <- ZIO.fromEither(principal.withResources(ServedResource.text(page, "public").public))
          result   <- complete
            .handle(Message.stateless(RequestId.Num(7), ClientRequest.ReadResource(uri)).json)
            .provide(complete.eventsLayer, WebhookTransport.unavailable)
        yield assertTrue(
          result.exists(json =>
            Message.decode(json) == Right(Message.Error(Some(RequestId.Num(7)), RpcError.Forbidden(None)))
          ),
          result.forall(!_.toJson.contains("verified identity missing")),
        )
      },
      test("resource gate errors retain request correlation without exposing internal diagnostics") {
        val diagnostic = "tenant:secret database-password=hidden"
        val errors     = Chunk(
          ResourceAccessError.Forbidden(diagnostic)   -> RpcError.Forbidden(None),
          ResourceAccessError.Unavailable(diagnostic) -> RpcError.Internal("Resource unavailable"),
        )
        ZIO
          .foreach(errors) { (failure, expected) =>
            for
              mcp <- ZIO.fromEither(
                Mcp
                  .from(Api("gate", "1"))
                  .flatMap(
                    _.withResources(ServedResource.text(page, "secret").authorize((_, _) => ZIO.fail(failure)))
                  )
              )
              result <- mcp.handle(Message.stateless(RequestId.Num(9), ClientRequest.ReadResource(uri)).json)
            yield result
              .exists(json => Message.decode(json) == Right(Message.Error(Some(RequestId.Num(9)), expected))) &&
              result.forall(!_.toJson.contains(diagnostic))
          }
          .map(results => assertTrue(results.forall(identity)))
      },
      test("unavailable readers remain distinct from forbidden access without exposing reader diagnostics") {
        val expected = Message.Error(Some(RequestId.Num(1)), RpcError.Internal("Resource unavailable"))
        for
          mcp <- ZIO.fromEither(
            Mcp
              .from(Api("offline", "1"))
              .flatMap(
                _.withResources(ServedResource(page, _ => ZIO.fail(ResourceAccessError.Unavailable("offline"))).public)
              )
          )
          result <- mcp.handle(Message.stateless(RequestId.Num(1), ClientRequest.ReadResource(uri)).json)
        yield assertTrue(
          result.exists(json => Message.decode(json) == Right(expected)),
          result.forall(!_.toJson.contains("offline")),
        )
      },
    )
    tests @@ TestAspect.timeout(10.seconds)
end ResourceAccessSpec
