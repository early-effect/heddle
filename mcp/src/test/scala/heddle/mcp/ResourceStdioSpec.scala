package heddle.mcp

import heddle.*
import heddle.mcp.protocol.{
  ClientRequest,
  Message,
  Notifications,
  ProtocolVersion,
  ReadResourceResult,
  RequestId,
  Resource,
  ResourceContents,
  ToolName,
}
import zio.stream.ZStream
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

object ResourceStdioSpec extends ZIOSpecDefault:
  private val uri                                   = "notes://stdio"
  private def request(value: ClientRequest): String = Message.request(RequestId.Num(1), value).json.toJson

  private enum Caller:
    case Verified(owner: SessionOwner)
    case Missing, Refused

  private enum ProbeError:
    case Closed, Undecodable
    case Pipe(cause: Throwable)

  private val currentOwner: ZIO[Caller, ResourceAccessError, SessionOwner] =
    ZIO.serviceWithZIO[Caller] {
      case Caller.Verified(owner) => ZIO.succeed(owner)
      case Caller.Missing         => ZIO.fail(ResourceAccessError.Forbidden("private missing identity diagnostic"))
      case Caller.Refused         => ZIO.fail(ResourceAccessError.Forbidden("private refused identity diagnostic"))
    }

  private def readMessage(pipe: LinePipe): IO[ProbeError, Message] =
    pipe.readLine.mapError(ProbeError.Pipe(_)).flatMap {
      case None       => ZIO.fail(ProbeError.Closed)
      case Some(line) =>
        ZIO
          .fromOption(line.fromJson[Json].toOption.flatMap(Message.decode(_).toOption))
          .orElseFail(ProbeError.Undecodable)
    }

  private def throughSentinel(pipe: LinePipe): IO[ProbeError, Chunk[Message]] =
    ZStream
      .repeatZIO(readMessage(pipe))
      .takeUntil {
        case Message.Notification(Notifications.ToolsListChanged, _) => true
        case _                                                       => false
      }
      .runCollect

  private def updated(message: Message): Boolean = message match
    case Message.Notification(Notifications.ResourceUpdated, params) => params.get("uri").contains(Json.Str(uri))
    case _                                                           => false

  private def readIs(message: Message, text: String): Boolean = message match
    case Message.Result(RequestId.Num(1), body) =>
      body.as[ReadResourceResult].exists(_.contents == Chunk(ResourceContents.Text(uri, None, text, None)))
    case _ => false

  private enum FailureSource:
    case ResourceUpdate, CallResult

  private def terminalWriteFailure(source: FailureSource): IO[NonEmptyChunk[McpBuildError], TestResult] =
    ZIO.scoped {
      for
        input        <- Queue.unbounded[Option[String]]
        output       <- Queue.unbounded[String]
        reject       <- Ref.make(false)
        released     <- Promise.make[Nothing, Unit]
        releaseCount <- Ref.make(0)
        failure = new java.io.IOException("terminal write failure")
        pipe    = new LinePipe:
          def readLine: IO[Throwable, Option[String]]      = input.take
          def writeLine(line: String): IO[Throwable, Unit] =
            reject.get.flatMap {
              case true  => ZIO.fail(failure)
              case false => output.offer(line).unit
            }
        served = ServedResource.text(Resource(uri, "stdio"), "body").public.onSubscribe { _ =>
          ZIO.acquireRelease(ZIO.unit)(_ => releaseCount.update(_ + 1) *> released.succeed(()).unit)
        }
        mcp <- ZIO.fromEither(
          Mcp
            .from(Api("stdio", "1"))
            .flatMap(_.withResources(served))
            .flatMap(_.tool[String]("echo")(value => ZIO.succeed(value)))
        )
        running <- mcp.stdio(pipe).forkScoped
        _       <- input.offer(Some(request(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None))))
        _       <- output.take
        _       <- input.offer(Some(request(ClientRequest.SubscribeResource(uri))))
        _       <- output.take
        _       <- reject.set(true)
        _       <- source match
          case FailureSource.ResourceUpdate => mcp.resourceUpdated(uri)
          case FailureSource.CallResult     =>
            input
              .offer(Some(request(ClientRequest.CallTool(ToolName("echo"), Json.Obj("value" -> Json.Str("done"))))))
              .unit
        exit  <- running.await
        _     <- released.await
        count <- releaseCount.get
      yield assertTrue(exit == Exit.fail(failure), count == 1)
    }

  def spec =
    val tests = suite("stdio resource lifetime")(
      test("each pipe binds its provided principal once and isolates private resource updates until connection close") {
        ZIO.scoped {
          for
            resolutions <- Ref.make(0)
            gates       <- Ref.make(Chunk.empty[(SessionOwner, ResourceRequest, ResourceOperation)])
            acquired    <- Ref.make(Map.empty[SessionOwner, Int])
            released    <- Ref.make(Map.empty[SessionOwner, Int])
            alice  = SessionOwner("alice")
            bob    = SessionOwner("bob")
            served = ServedResource(
              Resource(uri, "private"),
              context =>
                currentOwner.map { owner =>
                  Chunk(
                    ResourceContents.Text(uri, None, s"${owner.value}:${context.owner.fold("missing")(_.value)}", None)
                  )
                },
            ).authorize { (context, operation) =>
              currentOwner.flatMap { owner =>
                gates.update(_ :+ (owner, context, operation)) *>
                  ZIO.fail(ResourceAccessError.Forbidden("owner mismatch")).unless(context.owner.contains(owner)).unit
              }
            }.onSubscribe { _ =>
              currentOwner.flatMap { owner =>
                ZIO.acquireRelease(acquired.update(counts => counts.updated(owner, counts.getOrElse(owner, 0) + 1)))(
                  _ => released.update(counts => counts.updated(owner, counts.getOrElse(owner, 0) + 1))
                )
              }
            }
            mcp <- ZIO
              .fromEither(Mcp.from(Api("private-stdio", "1")).flatMap(_.withResources(served)))
              .map(_.withSessionOwner(_ => resolutions.update(_ + 1) *> currentOwner))
            (first, remoteFirst) <- ZIO.acquireRelease(LinePipe.connected) { (client, remote) =>
              client.close *> remote.close
            }
            (second, remoteSecond) <- ZIO.acquireRelease(LinePipe.connected) { (client, remote) =>
              client.close *> remote.close
            }
            runningFirst <- mcp
              .stdio(remoteFirst)
              .provideLayer(ZLayer.succeed[Caller](Caller.Verified(alice)))
              .forkScoped
            runningSecond <- mcp
              .stdio(remoteSecond)
              .provideLayer(ZLayer.succeed[Caller](Caller.Verified(bob)))
              .forkScoped
            reads <- ZIO.foreach(List(first, second)) { client =>
              for
                _ <- client.writeLine(request(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None)))
                _ <- readMessage(client)
                _ <- client.writeLine(request(ClientRequest.SubscribeResource(uri)))
                subscribed <- readMessage(client)
                _          <- client.writeLine(request(ClientRequest.ReadResource(uri)))
                read       <- readMessage(client)
              yield (subscribed, read)
            }
            _             <- mcp.resourceUpdated(alice, uri) *> mcp.toolsChanged
            aliceFirst    <- throughSentinel(first)
            bobFirst      <- throughSentinel(second)
            _             <- mcp.resourceUpdated(bob, uri) *> mcp.toolsChanged
            aliceSecond   <- throughSentinel(first)
            bobSecond     <- throughSentinel(second)
            seen          <- gates.get
            count         <- resolutions.get
            allocations   <- acquired.get
            _             <- first.close *> runningFirst.join
            firstReleased <- released.get
            _             <- second.close *> runningSecond.join
            allReleased   <- released.get
          yield assertTrue(
            count == 2,
            reads.forall { (subscribed, _) =>
              subscribed match
                case Message.Result(RequestId.Num(1), _) => true
                case _                                   => false
            },
            reads.lift(0).exists(pair => readIs(pair._2, "alice:alice")),
            reads.lift(1).exists(pair => readIs(pair._2, "bob:bob")),
            seen.size == 4,
            seen.forall { (owner, context, _) => context.owner.contains(owner) && context.sessionId.isDefined },
            seen.count(_._3 == ResourceOperation.Read) == 2,
            seen.count(_._3 == ResourceOperation.Subscribe) == 2,
            aliceFirst.count(updated) == 1,
            bobFirst.forall(message => !updated(message)),
            aliceSecond.forall(message => !updated(message)),
            bobSecond.count(updated) == 1,
            allocations.get(alice).contains(1),
            allocations.get(bob).contains(1),
            firstReleased.get(alice).contains(1),
            !firstReleased.contains(bob),
            allReleased.get(alice).contains(1),
            allReleased.get(bob).contains(1),
          )
        }
      },
      test("missing or refused connection identity fails before pipe input or resource acquisition") {
        for
          reads    <- Ref.make(0)
          writes   <- Ref.make(0)
          acquired <- Ref.make(0)
          served = ServedResource.text(Resource(uri, "private"), "body").public.onSubscribe(_ => acquired.update(_ + 1))
          mcp <- ZIO
            .fromEither(Mcp.from(Api("refused-stdio", "1")).flatMap(_.withResources(served)))
            .map(_.withSessionOwner(_ => currentOwner))
          exits <- ZIO.foreach(List(Caller.Missing, Caller.Refused)) { caller =>
            for
              input <- Queue.unbounded[Option[String]]
              _     <- input.offer(Some(request(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None))))
              _     <- input.offer(Some(request(ClientRequest.SubscribeResource(uri))))
              _     <- input.offer(None)
              pipe = new LinePipe:
                def readLine: IO[Throwable, Option[String]]       = reads.update(_ + 1) *> input.take
                def writeLine(_line: String): IO[Throwable, Unit] = writes.update(_ + 1)
              exit <- mcp.stdio(pipe).provideLayer(ZLayer.succeed[Caller](caller)).exit
            yield exit
          }
          readCount    <- reads.get
          writeCount   <- writes.get
          acquisitions <- acquired.get
        yield assertTrue(
          readCount == 0,
          writeCount == 0,
          acquisitions == 0,
          exits.forall(_.causeOption.flatMap(_.failureOption).exists {
            case error: java.io.IOException => error.getMessage == "stdio authentication failed"
            case _                          => false
          }),
        )
      },
      test("a terminal notification write failure stops blocked input and releases the connection lease") {
        terminalWriteFailure(FailureSource.ResourceUpdate)
      },
      test("a terminal request-result write failure stops blocked input and releases the connection lease") {
        terminalWriteFailure(FailureSource.CallResult)
      },
      test("concurrent pipes own distinct leases, EOF closes only its pipe, and interruption closes the other") {
        ZIO.scoped {
          for
            identities <- Ref.make(Set.empty[String])
            acquired   <- Ref.make(0)
            released   <- Ref.make(0)
            served = ServedResource.text(Resource(uri, "stdio"), "body").public.onSubscribe { context =>
              ZIO.acquireRelease(
                acquired.update(_ + 1) *> identities.update(_ ++ context.sessionId)
              )(_ => released.update(_ + 1))
            }
            mcp                    <- ZIO.fromEither(Mcp.from(Api("stdio", "1")).flatMap(_.withResources(served)))
            (first, remoteFirst)   <- LinePipe.connected
            (second, remoteSecond) <- LinePipe.connected
            runningFirst           <- mcp.stdio(remoteFirst).forkScoped
            runningSecond          <- mcp.stdio(remoteSecond).forkScoped
            _                      <- ZIO.foreachDiscard(List(first, second)) { client =>
              client.writeLine(request(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None))) *>
                client.readLine *> client.writeLine(request(ClientRequest.SubscribeResource(uri))) *> client.readLine
            }
            ids           <- identities.get
            count         <- acquired.get
            _             <- first.close
            _             <- runningFirst.join
            eofReleased   <- released.get
            _             <- mcp.resourceUpdated(uri)
            update        <- second.readLine
            _             <- runningSecond.interrupt
            finalReleased <- released.get
          yield assertTrue(
            ids.size == 2,
            count == 2,
            eofReleased == 1,
            finalReleased == 2,
            update.exists(_.contains("notifications/resources/updated")),
          )
        }
      },
      test("EOF releases resource leases and long-lived pulls before draining an accepted finite tool") {
        ZIO.scoped {
          for
            released     <- Promise.make[Nothing, Unit]
            started      <- Promise.make[Nothing, Unit]
            continue     <- Promise.make[Nothing, Unit]
            pullStarted  <- Promise.make[Nothing, Unit]
            pullReleased <- Promise.make[Nothing, Unit]
            events = Endpoint.get("events").stream[String]
            api    = Api("stdio", "1").stream(events) { _ =>
              ZIO.succeed(
                (ZStream.fromZIO(pullStarted.succeed(())).drain ++ ZStream.never)
                  .ensuring(pullReleased.succeed(()).unit)
              )
            }
            served = ServedResource.text(Resource(uri, "stdio"), "body").public.onSubscribe { _ =>
              ZIO.acquireRelease(ZIO.unit)(_ => released.succeed(()).unit)
            }
            mcp <- ZIO.fromEither(
              Mcp
                .from(api)
                .flatMap(_.withResources(served))
                .flatMap(_.tool[String]("wait")(_ => (started.succeed(()) *> continue.await).as("finished")))
            )
            (client, remote) <- LinePipe.connected
            running          <- mcp.stdio(remote).forkScoped
            _ <- client.writeLine(request(ClientRequest.Initialize(ProtocolVersion.Legacy, Json.Obj(), None)))
            _ <- client.readLine
            _ <- client.writeLine(request(ClientRequest.SubscribeResource(uri)))
            _ <- client.readLine
            _ <- client.writeLine(
              Message.request(RequestId.Num(2), ClientRequest.Listen(ToolName("get_events"), Json.Obj())).json.toJson
            )
            _ <- client.readLine
            _ <- pullStarted.await
            _ <- client.writeLine(
              request(ClientRequest.CallTool(ToolName("wait"), Json.Obj("value" -> Json.Str("x"))))
            )
            _            <- started.await
            _            <- client.close
            _            <- released.await
            _            <- pullReleased.await
            stillRunning <- running.poll
            _            <- continue.succeed(())
            _            <- running.join
            result       <- client.readLine
          yield assertTrue(stillRunning.isEmpty, result.exists(_.contains("finished")))
        }
      },
    )
    tests @@ TestAspect.timeout(10.seconds)
end ResourceStdioSpec
