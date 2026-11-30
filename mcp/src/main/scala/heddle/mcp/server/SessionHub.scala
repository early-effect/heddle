package heddle.mcp.server

import heddle.mcp.{ResourceAccessError, SessionOwner}
import heddle.mcp.protocol.{Message, RequestId, RpcError}
import zio.*
import zio.stream.ZStream

/** Session identity outlives GET listeners, subscription leases do not. */
final class SessionHub:
  private val sessions  = ConcurrentMap.empty[String, ResourceSession]
  private val stateless = ConcurrentMap.empty[RequestId, Fiber[?, ?]]

  def open(id: String, owner: Option[SessionOwner] = None): UIO[Unit] =
    ResourceSession.make(owner).flatMap(s => ZIO.succeed { sessions.putIfAbsent(id, s); () })

  def owner(id: Option[String]): IO[RpcError, Option[SessionOwner]] =
    id match
      case None        => ZIO.none
      case Some(value) =>
        ZIO.succeed(sessions.get(value)).flatMap {
          case None          => ZIO.fail(RpcError.InvalidRequest("unknown session"))
          case Some(session) => ZIO.succeed(session.owner)
        }

  def validate(id: String, owner: Option[SessionOwner]): IO[RpcError, Unit] =
    ZIO.succeed(sessions.get(id)).flatMap {
      case None          => ZIO.fail(RpcError.InvalidRequest("unknown session"))
      case Some(session) =>
        ZIO.fail(RpcError.Forbidden(Some("session owner mismatch"))).unless(session.owner == owner).unit
    }

  def close(id: String): UIO[Unit] =
    ZIO.uninterruptible {
      ZIO.succeed(sessions.remove(id)).flatMap(s => ZIO.foreachDiscard(s)(_.shutdown))
    }

  def track(session: Option[String], id: RequestId, fiber: Fiber[?, ?]): UIO[Unit] =
    session match
      case None      => ZIO.succeed { stateless.put(id, fiber); () }
      case Some(sid) =>
        ZIO.succeed(sessions.get(sid)).flatMap {
          case None    => fiber.interrupt.unit
          case Some(s) => s.track(id, fiber)
        }

  def untrack(session: Option[String], id: RequestId, fiber: Fiber[?, ?]): UIO[Unit] =
    session match
      case None      => ZIO.succeed { stateless.remove(id, fiber); () }
      case Some(sid) => ZIO.succeed(sessions.get(sid)).flatMap(s => ZIO.foreachDiscard(s)(_.untrack(id, fiber)))

  def interrupt(session: Option[String], id: RequestId): UIO[Unit] =
    (session match
      case None      => ZIO.succeed(stateless.get(id))
      case Some(sid) =>
        ZIO.succeed(sessions.get(sid)).flatMap {
          case None    => ZIO.none
          case Some(s) => s.fiber(id)
        }
    ).flatMap(f => ZIO.foreachDiscard(f)(_.interrupt.unit))

  def contains(id: String): UIO[Boolean] = ZIO.succeed(sessions.contains(id))

  def endSubscriptions(id: String): UIO[Unit] =
    ZIO.succeed(sessions.get(id)).flatMap(s => ZIO.foreachDiscard(s)(_.endSubscriptions))

  def retire(id: String): UIO[Unit] = endSubscriptions(id)

  def subscribe[R](
      id: String,
      uri: String,
      acquire: ZIO[R & Scope, ResourceAccessError, Unit] = ZIO.unit,
  ): ZIO[R, ResourceAccessError, Unit] =
    lookup(id).flatMap(_.subscribe(uri, acquire))

  def unsubscribe(id: String, uri: String): IO[ResourceAccessError, Unit] =
    lookup(id).flatMap(_.unsubscribe(uri))

  private def lookup(id: String): IO[ResourceAccessError, ResourceSession] =
    ZIO
      .succeed(sessions.get(id))
      .flatMap(ZIO.fromOption(_))
      .orElseFail(ResourceAccessError.Unavailable("session is closed"))

  def listeners(id: String): UIO[Int] =
    ZIO.succeed(sessions.get(id)).flatMap {
      case None    => ZIO.succeed(0)
      case Some(s) => s.listeners
    }

  /** Resource publications must select their audience before entering the hub. */
  def publish(note: Message.Notification, uri: Option[String], owner: Option[SessionOwner] = None): UIO[Unit] =
    ZIO
      .foreachDiscard(sessions.values.filter(s => owner.forall(o => s.owner.contains(o))))(_.offer(note, uri))

  def attach(id: String): ZIO[Scope, RpcError, Queue[Message]] =
    ZIO.succeed(sessions.get(id)).flatMap {
      case None    => ZIO.fail(RpcError.InvalidRequest("unknown session"))
      case Some(s) => s.listen
    }

  def events(id: String): ZStream[Any, RpcError, Message] =
    ZStream.unwrapScoped(attach(id).map(ZStream.fromQueue(_)))
end SessionHub

private[mcp] object ResourceSession:
  enum Phase:
    case Open, Retired, Closed

  final case class Lease(scope: Scope.Closeable, done: Promise[ResourceAccessError, Unit])
  final case class State(
      phase: Phase,
      leases: Map[String, Lease],
      ears: Map[Queue[Message], Unit],
      runs: Map[RequestId, Fiber[?, ?]],
  )

  def make(owner: Option[SessionOwner], beforeEnqueue: UIO[Unit] = ZIO.unit): UIO[ResourceSession] =
    for
      state <- Ref.make(State(Phase.Open, Map.empty, Map.empty, Map.empty))
      gate  <- Semaphore.make(1)
    yield new ResourceSession(owner, state, gate, beforeEnqueue)
end ResourceSession

private[mcp] final class ResourceSession private (
    val owner: Option[SessionOwner],
    state: Ref[ResourceSession.State],
    gate: Semaphore,
    beforeEnqueue: UIO[Unit],
):
  import ResourceSession.*

  private val closed = ResourceAccessError.Unavailable("subscription lifetime ended")

  private def release(leases: Iterable[Lease]): UIO[Unit] =
    ZIO.scoped {
      ZIO.foreachDiscard(leases)(lease => ZIO.addFinalizer(lease.done.fail(closed) *> lease.scope.close(Exit.unit)))
    }

  def subscribe[R](uri: String, acquire: ZIO[R & Scope, ResourceAccessError, Unit]): ZIO[R, ResourceAccessError, Unit] =
    ZIO.uninterruptibleMask { restore =>
      for
        scope <- Scope.make
        done  <- Promise.make[ResourceAccessError, Unit]
        fresh = Lease(scope, done)
        reserved <- gate.withPermit {
          state.modify { s =>
            s.phase match
              case Phase.Retired | Phase.Closed => (Left(closed), s)
              case Phase.Open                   =>
                s.leases.get(uri) match
                  case Some(existing) => (Right(Some(existing)), s)
                  case None           => (Right(None), s.copy(leases = s.leases.updated(uri, fresh)))
          }
        }
        _ <- reserved match
          case Left(error)           => scope.close(Exit.unit) *> ZIO.fail(error)
          case Right(Some(existing)) => scope.close(Exit.unit) *> restore(existing.done.await)
          case Right(None)           =>
            val run = for
              _ <- restore {
                ZIO.environmentWithZIO[R] { env =>
                  acquire.provideEnvironment(env.add[Scope](scope)).raceFirst(done.await)
                }
              }
              committed <- gate.withPermit {
                state.get.flatMap { s =>
                  s.phase match
                    case Phase.Open =>
                      if s.leases.get(uri).contains(fresh) then done.succeed(()) else ZIO.succeed(false)
                    case Phase.Retired | Phase.Closed => ZIO.succeed(false)
                }
              }
              _ <- ZIO.fail(closed).unless(committed)
            yield ()
            run.onExit {
              case Exit.Success(_)     => ZIO.unit
              case Exit.Failure(cause) =>
                gate.withPermit {
                  state.update(s => if s.leases.get(uri).contains(fresh) then s.copy(leases = s.leases - uri) else s)
                } *> done.failCause(cause) *> scope.close(Exit.unit)
            }
      yield ()
    }

  def unsubscribe(uri: String): IO[ResourceAccessError, Unit] =
    ZIO.uninterruptible {
      gate
        .withPermit {
          state.modify { s =>
            s.phase match
              case Phase.Open                   => (Right(s.leases.get(uri)), s.copy(leases = s.leases - uri))
              case Phase.Retired | Phase.Closed => (Left(closed), s)
          }
        }
        .flatMap(ZIO.fromEither(_))
        .flatMap(lease => release(lease))
    }

  def listeners: UIO[Int] = state.get.map(_.ears.size)

  def track(id: RequestId, fiber: Fiber[?, ?]): UIO[Unit] =
    gate
      .withPermit {
        state.modify { s =>
          s.phase match
            case Phase.Open                   => (true, s.copy(runs = s.runs.updated(id, fiber)))
            case Phase.Retired | Phase.Closed => (false, s)
        }
      }
      .flatMap(open => ZIO.unless(open)(fiber.interrupt.unit).unit)

  def untrack(id: RequestId, fiber: Fiber[?, ?]): UIO[Unit] =
    gate.withPermit {
      state.update(s => if s.runs.get(id).contains(fiber) then s.copy(runs = s.runs - id) else s)
    }

  def fiber(id: RequestId): UIO[Option[Fiber[?, ?]]] = state.get.map(_.runs.get(id))

  def listen: ZIO[Scope, RpcError, Queue[Message]] =
    ZIO.acquireRelease {
      for
        queue <- Queue.unbounded[Message]
        open  <- gate.withPermit {
          state.modify { s =>
            s.phase match
              case Phase.Open                   => (true, s.copy(ears = s.ears.updated(queue, ())))
              case Phase.Retired | Phase.Closed => (false, s)
          }
        }
        _ <- if open then ZIO.unit else queue.shutdown *> ZIO.fail(RpcError.InvalidRequest("session is closed"))
      yield queue
    } { queue =>
      gate
        .withPermit {
          state.modify { s =>
            val ears = s.ears - queue
            if ears.isEmpty then (s.leases.values, s.copy(ears = ears, leases = Map.empty))
            else (Iterable.empty[Lease], s.copy(ears = ears))
          }
        }
        .flatMap(release)
        .ensuring(queue.shutdown)
    }

  def offer(note: Message.Notification, uri: Option[String]): UIO[Unit] =
    gate.withPermit {
      state.get.flatMap { s =>
        val ready = s.phase match
          case Phase.Retired | Phase.Closed => ZIO.succeed(false)
          case Phase.Open                   =>
            uri match
              case None    => ZIO.succeed(true)
              case Some(u) =>
                s.leases.get(u) match
                  case None        => ZIO.succeed(false)
                  case Some(lease) =>
                    lease.done.poll.flatMap {
                      case None         => ZIO.succeed(false)
                      case Some(result) => result.as(true).orElseSucceed(false)
                    }
        ready.flatMap { wanted =>
          ZIO.when(wanted)(beforeEnqueue *> ZIO.foreachDiscard(s.ears.keys)(enqueue(_, note))).unit
        }
      }
    }

  private def enqueue(queue: Queue[Message], note: Message.Notification): UIO[Unit] =
    ZIO.uninterruptible {
      queue
        .offer(note)
        .catchAllCause { cause =>
          if cause.isInterrupted then
            queue.isShutdown.flatMap(shut => if shut then ZIO.succeed(false) else ZIO.refailCause(cause))
          else ZIO.refailCause(cause)
        }
        .unit
    }

  def endSubscriptions: UIO[Unit] =
    ZIO.uninterruptible {
      gate
        .withPermit {
          state.modify { s =>
            s.phase match
              case Phase.Open                   => (s.leases.values, s.copy(phase = Phase.Retired, leases = Map.empty))
              case Phase.Retired | Phase.Closed => (Iterable.empty[Lease], s)
          }
        }
        .flatMap(release)
    }

  def shutdown: UIO[Unit] =
    ZIO.uninterruptible {
      gate
        .withPermit {
          state.getAndSet(State(Phase.Closed, Map.empty, Map.empty, Map.empty))
        }
        .flatMap { old =>
          release(old.leases.values)
            .ensuring(ZIO.foreachDiscard(old.ears.keys)(_.shutdown))
            .ensuring(ZIO.foreachDiscard(old.runs.values)(_.interrupt.unit))
        }
    }
end ResourceSession
