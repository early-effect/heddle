package heddle.mcp.transport

import heddle.LinePipe
import heddle.http.header.Headers
import heddle.mcp.Session
import heddle.mcp.protocol.{Era, Message, Methods, ProtocolVersion, RequestId, RequestMeta, RpcError}
import heddle.mcp.server.{Engine, SessionHub}
import zio.json.*
import zio.json.ast.Json
import zio.stream.ZStream
import zio.{Chunk, Exit, Fiber, Promise, Queue, Ref, Scope, Semaphore, UIO, ZIO}

/** Newline-delimited JSON-RPC on one pipe. `initialize` is answered before the next line is read. Every other request
  * runs on its own fiber, so the next line can be read while a tool is still running, and that tool can publish a
  * notification ahead of its result. One permit covers every write. A 2026-07-28 request, or `server/discover`, is
  * answered statelessly; `initialize` switches the pipe to a 2025-11-25 session.
  */
object Stdio:
  private enum Failure:
    case Input(cause: Throwable)
    case Output(cause: Throwable)
    case Authentication(error: RpcError)
    case SessionClosed

    def throwable: Throwable = this match
      case Input(cause)      => cause
      case Output(cause)     => cause
      case Authentication(_) => new java.io.IOException("stdio authentication failed")
      case SessionClosed     => new java.io.IOException("stdio session closed")
  end Failure

  private enum RequestKind:
    case Finite, Listen

  private final case class Running(kind: RequestKind, fiber: Fiber[Failure, Unit])
  private final case class Connection(
      id: String,
      writes: Semaphore,
      running: Ref[Chunk[Running]],
      terminal: Promise[Failure, Nothing],
      queue: Queue[Message],
  )

  def run[R](engine: Engine[R], hub: SessionHub, pipe: LinePipe): ZIO[R, Throwable, Unit] =
    val connection = ZIO.scoped {
      for
        owner    <- engine.owner(Headers.empty).mapError(Failure.Authentication(_))
        writes   <- Semaphore.make(1)
        running  <- Ref.make(Chunk.empty[Running])
        terminal <- Promise.make[Failure, Nothing]
        raw      <- heddle.internal.Ids.uuid
        sessionId = raw.toString
        _     <- ZIO.acquireRelease(hub.open(sessionId, owner))(_ => hub.close(sessionId))
        queue <- hub.attach(sessionId).mapError(_ => Failure.SessionClosed)
        _     <- serve(engine, hub, pipe, Connection(sessionId, writes, running, terminal, queue))
      yield ()
    }
    connection.mapError(_.throwable)

  private def serve[R](
      engine: Engine[R],
      hub: SessionHub,
      pipe: LinePipe,
      connection: Connection,
  ): ZIO[R & Scope, Failure, Unit] =
    def emit(msg: Message): ZIO[Any, Failure, Unit] =
      connection.writes
        .withPermit(pipe.writeLine(msg.json.toJson).mapError(Failure.Output(_)))
        .tapError(error => connection.terminal.fail(error).unit)

    def send(note: Message.Notification): UIO[Unit] =
      emit(note).catchAll(_ => ZIO.interrupt *> ZIO.unit)

    def write(out: Option[Message]): ZIO[Any, Failure, Unit] =
      out match
        case None      => ZIO.unit
        case Some(msg) => emit(msg)

    def answer(msg: Message, era: Era): ZIO[R, Nothing, Option[Message]] =
      engine.respond(msg, Headers.empty, era, Some(connection.id))

    def openListen(id: RequestId, params: Json.Obj, era: Era): ZIO[R, Failure, Unit] =
      engine.openListen(id, params, Headers.empty, era).flatMap {
        case Left(err)       => write(Some(err))
        case Right(messages) => messages.foreach(message => write(Some(message)))
      }

    def release(id: RequestId, self: Promise[Nothing, Fiber[Failure, Unit]]): UIO[Unit] =
      self.await.flatMap { fiber =>
        hub.untrack(Some(connection.id), id, fiber) *>
          connection.running.update(_.filterNot(_.fiber == fiber))
      }

    // Register before releasing the body; restore interruption for cancellation and connection shutdown.
    def forkRequest(id: RequestId, kind: RequestKind, effect: ZIO[R, Failure, Unit]): ZIO[R & Scope, Nothing, Unit] =
      ZIO.uninterruptible {
        for
          gate <- Promise.make[Nothing, Unit]
          self <- Promise.make[Nothing, Fiber[Failure, Unit]]
          body = (gate.await *> effect).interruptible.ensuring(release(id, self))
          fiber <- body.forkScoped
          _     <- self.succeed(fiber)
          _     <- hub.track(Some(connection.id), id, fiber)
          _     <- connection.running.update(_ :+ Running(kind, fiber))
          _     <- gate.succeed(())
        yield ()
      }

    def route(msg: Message, era: Era): ZIO[R & Scope, Failure, Unit] =
      msg match
        case Message.Request(_, Methods.Initialize, _) =>
          answer(msg, era).flatMap(write)
        case Message.Request(id, Methods.Listen, params) =>
          forkRequest(id, RequestKind.Listen, openListen(id, params, era))
        case Message.Request(id, _, _) =>
          forkRequest(id, RequestKind.Finite, Session.bind(send)(answer(msg, era)).flatMap(write))
        case _ =>
          answer(msg, era).flatMap(write)

    def stopPulls: UIO[Unit] =
      connection.running.get.flatMap { running =>
        ZIO.foreachDiscard(running.filter(_.kind == RequestKind.Listen))(_.fiber.interrupt.unit)
      }

    def drain: ZIO[Any, Failure, Unit] =
      connection.running.get.flatMap { running =>
        ZIO.foreachDiscard(running.filter(_.kind == RequestKind.Finite)) { request =>
          request.fiber.await.flatMap {
            case Exit.Success(_)                                => ZIO.unit
            case Exit.Failure(cause) if cause.isInterruptedOnly => ZIO.unit
            case Exit.Failure(cause)                            => ZIO.failCause(cause)
          }
        }
      }

    def loop(era: Era): ZIO[R & Scope, Failure, Unit] =
      pipe.readLine.mapError(Failure.Input(_)).flatMap {
        case None       => hub.endSubscriptions(connection.id) *> stopPulls *> drain
        case Some(line) =>
          if line.isBlank then loop(era)
          else
            decode(line) match
              case Left(err)  => emit(err) *> loop(era)
              case Right(msg) =>
                val next = eraOf(msg, era)
                route(msg, next) *> loop(next)
      }

    val notifications = ZStream
      .fromQueue(connection.queue)
      .foreach(emit)
      .catchAll(error => connection.terminal.fail(error).unit)
    notifications.forkScoped *> loop(Era.Stateless).raceFirst(connection.terminal.await)
  end serve

  private def decode(line: String): Either[Message, Message] =
    line.fromJson[Json].left.map(_ => Message.Error(None, RpcError.ParseError("Parse error"))).flatMap(Message.decode)

  private def eraOf(msg: Message, current: Era): Era =
    msg match
      case Message.Request(_, Methods.Initialize, _) => Era.Session
      case Message.Request(_, Methods.Discover, _)   => Era.Stateless
      case Message.Request(_, _, p) if RequestMeta.of(p).protocolVersion.contains(ProtocolVersion.Current) =>
        Era.Stateless
      case _ => current
end Stdio
