package heddle.mcp

import heddle.*
import heddle.mcp.protocol.{Cancelled, ClientRequest, Message, Methods, ProtocolVersion, RequestId, RpcError}
import heddle.mcp.transport.Http
import heddle.route.Routes
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object HttpInitializationSpec extends ZIOSpecDefault:
  private val alice          = SessionOwner("alice")
  private val bob            = SessionOwner("bob")
  private val initialization = ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None)
  private final case class Caller(identity: Either[ResourceAccessError, SessionOwner])
  private enum ProbeError:
    case MissingSession

  private def post(message: Message): Request = Request.post("/mcp", Body.json(message.json.toJson))

  private def initialized(response: Response): IO[ProbeError, String] =
    ZIO.fromOption(response.header(Http.SessionHeader)).orElseFail(ProbeError.MissingSession)

  private def decoded(response: Response): Option[Message] =
    response.body.text.flatMap(_.fromJson[Json].toOption).flatMap(Message.decode(_).toOption)

  private def routes(mcp: Mcp[Caller], identity: Either[ResourceAccessError, SessionOwner]): Routes[Any, Nothing] =
    mcp.routes.provided[Caller, Any](_ => ZIO.succeed(Caller(identity)))

  def spec =
    val tests = suite("HTTP initialization and ownership")(
      test("malformed initialize retains its request id but issues no session, then a valid initialize works") {
        for
          mcp  <- ZIO.fromEither(Mcp.from(Api("initialize", "1")))
          bad  <- mcp.routes(post(new Message.Request(RequestId.Num(7), Methods.Initialize, Json.Obj())))
          good <- mcp.routes(post(Message.request(RequestId.Num(8), initialization)))
          id   <- initialized(good)
          ping <- mcp.routes(
            post(Message.request(RequestId.Num(9), ClientRequest.Ping)).withHeader(Http.SessionHeader, id)
          )
        yield assertTrue(
          bad.status == Status.BadRequest,
          bad.header(Http.SessionHeader).isEmpty,
          decoded(bad).exists {
            case Message.Error(Some(RequestId.Num(7)), _: RpcError.InvalidParams) => true
            case _                                                                => false
          },
          good.status == Status.Ok,
          decoded(good).exists {
            case Message.Result(RequestId.Num(8), _) => true
            case _                                   => false
          },
          ping.status == Status.Ok,
        )
      },
      test("initialize notifications have no response or session even when their params are valid") {
        for
          mcp       <- ZIO.fromEither(Mcp.from(Api("initialize", "1")))
          valid     <- mcp.routes(post(new Message.Notification(Methods.Initialize, initialization.params)))
          malformed <- mcp.routes(post(new Message.Notification(Methods.Initialize, Json.Obj())))
          good      <- mcp.routes(post(Message.request(RequestId.Num(3), initialization)))
          id        <- initialized(good)
          ping      <- mcp.routes(
            post(Message.request(RequestId.Num(4), ClientRequest.Ping)).withHeader(Http.SessionHeader, id)
          )
        yield assertTrue(
          valid.status == Status.Accepted,
          valid.body.text.exists(_.isEmpty),
          valid.header(Http.SessionHeader).isEmpty,
          malformed.status == Status.Accepted,
          malformed.body.text.exists(_.isEmpty),
          malformed.header(Http.SessionHeader).isEmpty,
          ping.status == Status.Ok,
        )
      },
      test(
        "owner refusal rejects every HTTP control with fixed empty HTTP errors, including cancellation notifications"
      ) {
        for
          mcp <- ZIO.fromEither(Mcp.from(Api("ownership", "1"))).map {
            _.withSessionOwner(_ => ZIO.serviceWithZIO[Caller](caller => ZIO.fromEither(caller.identity)))
          }
          allowed     = routes(mcp, Right(alice))
          forged      = routes(mcp, Right(bob))
          missing     = routes(mcp, Left(ResourceAccessError.Forbidden("private authentication diagnostic")))
          unavailable = routes(mcp, Left(ResourceAccessError.Unavailable("private identity provider diagnostic")))
          opened <- allowed(post(Message.request(RequestId.Num(1), initialization)))
          id     <- initialized(opened)
          controls = List(
            Request.get("/mcp").withHeader("Accept", "text/event-stream"),
            Request(Method.DELETE, Url.parse("/mcp")),
            post(Message.request(RequestId.Num(2), ClientRequest.Ping)),
            post(Message.stateless(RequestId.Num(3), ClientRequest.Ping))
              .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value)
              .withHeader(Http.MethodHeader, Methods.Ping),
            post(Cancelled(RequestId.Num(4), None).message)
              .withHeader(Http.ProtocolHeader, ProtocolVersion.Current.value),
          ).map(_.withHeader(Http.SessionHeader, id))
          refused <- ZIO.foreach(controls)(forged(_))
          absent  <- ZIO.foreach(controls)(missing(_))
          offline <- ZIO.foreach(controls)(unavailable(_))
          ping    <- allowed(
            post(Message.request(RequestId.Num(5), ClientRequest.Ping)).withHeader(Http.SessionHeader, id)
          )
          deleted <- allowed(Request(Method.DELETE, Url.parse("/mcp")).withHeader(Http.SessionHeader, id))
        yield assertTrue(
          refused.forall(response => response.status == Status.Forbidden && response.body.text.exists(_.isEmpty)),
          absent.forall(response => response.status == Status.Forbidden && response.body.text.exists(_.isEmpty)),
          offline.forall(response =>
            response.status == Status.ServiceUnavailable && response.body.text.exists(_.isEmpty)
          ),
          refused.forall(_.headers.contentType.isEmpty),
          absent.forall(_.headers.contentType.isEmpty),
          offline.forall(_.headers.contentType.isEmpty),
          ping.status == Status.Ok,
          deleted.status == Status.Ok,
        )
      },
    )
    tests @@ TestAspect.timeout(10.seconds)
end HttpInitializationSpec
