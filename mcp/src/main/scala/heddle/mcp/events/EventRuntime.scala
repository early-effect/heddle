package heddle.mcp.events

import heddle.mcp.protocol.{ClientRequest, EventName, RpcError}
import zio.json.ast.Json
import zio.{Chunk, Clock, Config, Duration, Exit, IO, Queue, Random, Ref, Scope, Semaphore, UIO, URIO, ZIO, ZLayer}

import java.time.Instant

/** Ring and webhook subscriptions. The clock and the sender are read on each call. The permit covers one transition. A
  * snapshot write finishes before the transition is visible, and a refused write leaves the previous log in place.
  */
private[heddle] object EventRuntime:
  def layer(
      decls: Chunk[ErasedEvent[?, ?]],
      policy: TtlPolicy,
      verification: VerificationPolicy,
      allow: (Principal, EventName, Json.Obj) => UIO[Boolean],
  ): ZLayer[Any, Config.Error, Events] =
    ZLayer.scoped {
      for
        silence <- ZIO.config(NoAcceptedDelivery.descriptor)
        store   <- SubscriptionStore.openMemory(policy.maxSubscriptions)
        live    <- assemble(decls, policy, verification, allow, silence.duration, store, EventLog.LogState.empty)
      yield live
    }

  def stored(
      decls: Chunk[ErasedEvent[?, ?]],
      policy: TtlPolicy,
      verification: VerificationPolicy,
      allow: (Principal, EventName, Json.Obj) => UIO[Boolean],
  ): ZLayer[SubscriptionStore, StoreError | Config.Error, Events] =
    ZLayer.scoped {
      for
        silence <- ZIO.config(NoAcceptedDelivery.descriptor)
        store   <- ZIO.service[SubscriptionStore]
        loaded  <- store.snapshot
        at      <- Clock.instant
        initial <- ZIO.fromEither(EventLog.restore(decls, loaded, at))
        live    <- assemble(decls, policy, verification, allow, silence.duration, store, initial)
      yield live
    }

  private def assemble(
      decls: Chunk[ErasedEvent[?, ?]],
      policy: TtlPolicy,
      verification: VerificationPolicy,
      allow: (Principal, EventName, Json.Obj) => UIO[Boolean],
      silence: Duration,
      store: SubscriptionStore,
      initial: EventLog.LogState,
  ): ZIO[Scope, Nothing, Events] =
    for
      state   <- Ref.make(initial)
      gate    <- Semaphore.make(1)
      arms    <- Ref.make(Map.empty[String, Scope.Closeable])
      expired <- Queue.unbounded[String]
      live = Live(decls, policy, verification, allow, silence, state, gate, store, arms, expired)
      _ <- ZIO.foreachDiscard(initial.subs)(sub => live.arm(sub.id))
      _ <- live.supervise.forkScoped
      _ <- ZIO.addFinalizer(live.preserveAll)
    yield live

  private final class Live(
      decls: Chunk[ErasedEvent[?, ?]],
      policy: TtlPolicy,
      verification: VerificationPolicy,
      allow: (Principal, EventName, Json.Obj) => UIO[Boolean],
      silence: Duration,
      state: Ref[EventLog.LogState],
      gate: Semaphore,
      store: SubscriptionStore,
      arms: Ref[Map[String, Scope.Closeable]],
      expired: Queue[String],
  ) extends Events:
    def list(cursor: Option[String]): UIO[Either[RpcError, Json.Obj]] =
      ZIO.succeed(Right(EventLog.list(decls, cursor)))

    def poll(who: Option[Principal], request: ClientRequest.PollEvents): UIO[Either[RpcError, Json.Obj]] =
      now.flatMap { at =>
        looseM { current =>
          val kept = EventLog.housekeep(current, decls, at, policy, silence)
          decls.find(_.name == request.name) match
            case None        => ZIO.succeed((kept, Left(RpcError.NotFound(Some("event")))))
            case Some(event) =>
              event.arguments(request.arguments) match
                case Left(error) => ZIO.succeed((kept, Left(error)))
                case Right(_)    =>
                  who match
                    case None            => ZIO.succeed(EventLog.poll(kept, decls, event, request, at, policy, silence))
                    case Some(principal) =>
                      allow(principal, event.name, request.arguments).map { ok =>
                        if !ok then (kept, Left(RpcError.Forbidden(None)))
                        else EventLog.poll(kept, decls, event, request, at, policy, silence)
                      }
        }
      }

    def subscribe(
        who: Option[Principal],
        request: ClientRequest.SubscribeEvents,
    ): URIO[WebhookTransport, Either[RpcError, Json.Obj]] =
      for
        at    <- now
        nonce <- token
        step  <- strictM { current =>
          val (kept, pre) = EventLog.prelude(current, decls, request, who, at, policy, silence)
          pre match
            case EventLog.Prelude.Stop(error)           => ZIO.succeed((kept, EventLog.SubscribeStep.Failed(error)))
            case EventLog.Prelude.Ask(event, principal) =>
              allow(principal, event.name, request.arguments).map { ok =>
                EventLog.granted(kept, policy, verification, event, principal, request, ok, nonce, at)
              }
        }.catchAll(error => ZIO.succeed(EventLog.SubscribeStep.Failed(asRpc(error))))
        decided <- step match
          case EventLog.SubscribeStep.Failed(error)                   => ZIO.left(error)
          case EventLog.SubscribeStep.Ready(id, truncated, refreshed) => ZIO.right((id, truncated, refreshed))
          case EventLog.SubscribeStep.Challenge(pending)              => handshake(pending)
        out <- decided match
          case Left(error)                       => ZIO.left(error)
          case Right((id, truncated, refreshed)) =>
            drain(id, EventLog.Batch) *> loose { current =>
              EventLog.subOf(current, id) match
                case None      => (current, Left(RpcError.NotFound(Some("subscription"))))
                case Some(sub) =>
                  (current, Right(EventLog.subscribeResult(sub, truncated, refreshed, policy, silence)))
            }
      yield out

    def unsubscribe(
        who: Option[Principal],
        request: ClientRequest.UnsubscribeEvents,
    ): UIO[Either[RpcError, Json.Obj]] =
      now.flatMap { at =>
        strictM { current =>
          who match
            case None =>
              val kept = EventLog.housekeep(current, decls, at, policy, silence)
              ZIO.succeed((kept, Left(RpcError.Forbidden(None))))
            case Some(principal) =>
              decls.find(_.name == request.name) match
                case None =>
                  val kept = EventLog.housekeep(current, decls, at, policy, silence)
                  ZIO.succeed((kept, Left(RpcError.NotFound(Some("event")))))
                case Some(event) =>
                  allow(principal, event.name, request.arguments).map { ok =>
                    if !ok then
                      val kept = EventLog.housekeep(current, decls, at, policy, silence)
                      (kept, Left(RpcError.Forbidden(None)))
                    else EventLog.unsubscribe(current, decls, principal, request, at, policy, silence)
                  }
        }.catchAll(error => ZIO.succeed(Left(asRpc(error))))
      }

    def publish(
        name: EventName,
        eventId: EventId,
        data: Json,
        at: Instant,
    ): ZIO[WebhookTransport, EmitError, Unit] =
      for
        clockNow <- now
        stored   <- strict { current =>
          EventLog.append(current, decls, name, eventId, data, at, clockNow, policy, silence) match
            case Left(error) => (current, Left(error))
            case Right(next) => (next, Right(()))
        }.mapError(_ => EmitError.NotDurable)
        _ <- ZIO.fromEither(stored)
        _ <- drainAll
      yield ()

    def maintain: URIO[WebhookTransport, Unit] =
      now.flatMap { at =>
        loose { current => (EventLog.housekeep(current, decls, at, policy, silence), ()) }
      } *> drainAll

    def renew(by: Duration): IO[StoreError, Unit] =
      now.flatMap { at =>
        strict { current => (EventLog.renew(current, decls, by, at, policy, silence), ()) }
      }

    private[EventRuntime] def arm(id: String): UIO[Unit] =
      for
        child <- Scope.make
        _     <- child.extend(store.watch(id, expired.offer(id).unit))
        _     <- arms.update(_.updated(id, child))
      yield ()

    private[EventRuntime] def supervise: UIO[Unit] =
      expired.take.flatMap(onExpired).forever

    private[EventRuntime] def preserveAll: UIO[Unit] =
      arms.get.flatMap { all =>
        ZIO.foreachDiscard(all.keys) { id =>
          store.markKept(id) *> disarm(id)
        }
      }

    private def handshake(
        pending: EventLog.Pending
    ): URIO[WebhookTransport, Either[RpcError, (String, Boolean, Boolean)]] =
      for
        at     <- now
        posted <- post(EventLog.challengeCall(pending, at))
        verdict = posted match
          case Left(fault)  => Left(EventLog.challengeFault(fault))
          case Right(reply) => EventLog.challengeResult(reply, pending.nonce)
        saved <- verdict match
          case Left(error) => ZIO.left(error)
          case Right(_)    =>
            now.flatMap { later =>
              strict { current =>
                EventLog.commit(current, policy, pending, later) match
                  case Left(error)              => (current, Left(error))
                  case Right((next, id, fresh)) => (next, Right((id, pending.truncated, fresh)))
              }.catchAll(error => ZIO.succeed(Left(asRpc(error))))
            }
      yield saved

    private def drainAll: URIO[WebhookTransport, Unit] =
      loose { current => (current, current.subs.map(_.id)) }.flatMap { ids =>
        ZIO.foreachDiscard(ids)(id => drain(id, EventLog.Batch))
      }

    private def drain(subId: String, budget: Int): URIO[WebhookTransport, Unit] =
      if budget <= 0 then ZIO.unit
      else
        for
          stamp <- token
          at    <- now
          next  <- claimOne(subId, stamp, at)
          _     <- next match
            case (None, notes)          => logNotices(notes)
            case (Some(sending), notes) => logNotices(notes) *> deliver(subId, sending) *> drain(subId, budget - 1)
        yield ()

    private def claimOne(
        subId: String,
        stamp: String,
        at: Instant,
    ): UIO[(Option[EventLog.Sending], Chunk[EventLog.Notice])] =
      looseM { current =>
        current.subs.find(_.id == subId) match
          case None      => ZIO.succeed((current, (None, Chunk.empty)))
          case Some(sub) =>
            EventName.from(sub.name) match
              case Left(_) =>
                val (next, sending, notes) =
                  EventLog.claim(current, policy, decls, subId, stamp, at, allowed = false)
                ZIO.succeed((next, (sending, notes)))
              case Right(name) =>
                allow(Principal(sub.principal), name, sub.arguments).map { ok =>
                  val (next, sending, notes) = EventLog.claim(current, policy, decls, subId, stamp, at, ok)
                  (next, (sending, notes))
                }
      }

    private def deliver(subId: String, sending: EventLog.Sending): URIO[WebhookTransport, Unit] =
      val posted = post(sending.call)
      posted.foldCauseZIO(
        cause =>
          loose { current => (EventLog.clearBusy(current, subId, sending.webhookId), ()) } *> ZIO.failCause(cause),
        result =>
          now.flatMap { at =>
            strict { current =>
              val outcome       = result.fold(EventLog.outcomeOf, EventLog.outcomeOf)
              val (next, notes) = EventLog.settle(current, policy, subId, sending.webhookId, outcome, at)
              (next, notes)
            }.foldZIO(
              _ => loose { current => (EventLog.clearBusy(current, subId, sending.webhookId), ()) },
              logNotices,
            )
          },
      )

    private def post(call: WebhookCall): URIO[WebhookTransport, Either[DeliveryFault, DeliveryReply]] =
      ZIO.serviceWithZIO[WebhookTransport](_.post(call).either)

    private def onExpired(id: String): UIO[Unit] =
      now.flatMap { at =>
        loose { current =>
          val kept     = EventLog.housekeep(current, decls, at, policy, silence)
          val deadline = kept.subs.find(_.id == id).map(sub => EventLog.expiresAt(sub, policy, silence))
          (kept, deadline)
        }.flatMap {
          case None         => disarm(id)
          case Some(moment) => store.touch(id, moment) *> rewatch(id)
        }
      }

    private def rewatch(id: String): UIO[Unit] =
      arms.get.flatMap { all =>
        all.get(id) match
          case None        => arm(id)
          case Some(child) => child.extend(store.watch(id, expired.offer(id).unit))
      }

    private def disarm(id: String): UIO[Unit] =
      arms.modify { all =>
        val closing = all.get(id) match
          case None        => ZIO.unit
          case Some(child) => child.close(Exit.unit)
        (closing, all - id)
      }.flatten

    private def realign(before: EventLog.LogState, after: EventLog.LogState): UIO[Unit] =
      val beforeIds = before.subs.map(_.id).toSet
      val afterIds  = after.subs.map(_.id).toSet
      for
        _ <- ZIO.foreachDiscard(beforeIds.filterNot(afterIds.contains))(disarm)
        _ <- ZIO.foreachDiscard(after.subs) { sub =>
          store.touch(sub.id, EventLog.expiresAt(sub, policy, silence))
        }
        _ <- ZIO.foreachDiscard(after.subs.filterNot(sub => beforeIds.contains(sub.id)))(sub => arm(sub.id))
      yield ()

    private def strict[A](f: EventLog.LogState => (EventLog.LogState, A)): IO[StoreError, A] =
      gate.withPermit {
        state.get.flatMap { current =>
          val (next, value) = f(current)
          save(current, next).as(value)
        }
      }

    private def strictM[A](f: EventLog.LogState => UIO[(EventLog.LogState, A)]): IO[StoreError, A] =
      gate.withPermit {
        state.get.flatMap { current =>
          f(current).flatMap { (next, value) =>
            save(current, next).as(value)
          }
        }
      }

    private def loose[A](f: EventLog.LogState => (EventLog.LogState, A)): UIO[A] =
      gate.withPermit {
        state.get.flatMap { current =>
          val (next, value) = f(current)
          save(current, next).catchAll(_ => ZIO.unit).as(value)
        }
      }

    private def looseM[A](f: EventLog.LogState => UIO[(EventLog.LogState, A)]): UIO[A] =
      gate.withPermit {
        state.get.flatMap { current =>
          f(current).flatMap { (next, value) =>
            save(current, next).catchAll(_ => ZIO.unit).as(value)
          }
        }
      }

    private def save(current: EventLog.LogState, next: EventLog.LogState): IO[StoreError, Unit] =
      val removed = current.subs.filterNot(sub => next.subs.exists(_.id == sub.id))
      val stored  =
        if EventLog.snapshot(current) == EventLog.snapshot(next) then state.set(next)
        else store.replace(EventLog.snapshot(next)) *> realign(current, next) *> state.set(next)
      stored *> logExpired(removed)

    private def logNotices(notes: Chunk[EventLog.Notice]): UIO[Unit] =
      ZIO.foreachDiscard(notes) {
        case EventLog.Notice.Failed(id, name, cursor, reason) =>
          ZIO.logWarning(s"event delivery failed id=$id name=$name cursor=$cursor reason=$reason")
        case EventLog.Notice.GaveUp(id, name, cursor, reason) =>
          ZIO.logWarning(s"event delivery gave up id=$id name=$name cursor=$cursor reason=$reason")
      }

    private def logExpired(removed: Vector[EventLog.Sub]): UIO[Unit] =
      now.flatMap { at =>
        ZIO.foreachDiscard(removed) { sub =>
          EventLog.expiryReason(sub, at, policy, silence) match
            case None =>
              ZIO.unit
            case Some(reason) =>
              ZIO.logWarning(s"event subscription expired id=${sub.id} name=${sub.name} reason=$reason")
        }
      }

    private def asRpc(error: StoreError): RpcError =
      error match
        case StoreError.Capacity(limit) => RpcError.ResourceExhausted("subscriptions", Some(limit))
        case _                          => RpcError.Internal("subscription store")

    private def now: UIO[Instant] =
      Clock.instant

    private def token: UIO[String] =
      Random.nextBytes(16).map(Digests.hex)
  end Live
end EventRuntime
