package heddle.mcp.events

import heddle.mcp.protocol.{CallbackFailure, ClientRequest, DeliveryHeaders, EventName, RpcError, TtlRequest}
import zio.json.EncoderOps
import zio.json.ast.Json
import zio.{Chunk, Duration}

import java.time.Instant
import scala.util.Try

/** The ring and the webhook subscriptions. Pure so the service can hold the lock only around these transitions. One
  * subscription has one in-flight message: a second drain sees `busy` and leaves it alone.
  */
private[events] object EventLog:
  val Batch: Int      = 50
  val NextPollMs: Int = 30000

  final case class Occurred(seq: Long, eventId: String, at: Instant, data: Json)

  final case class Series(head: Long, events: Vector[Occurred])

  enum FlightKind:
    case Occurrence(seq: Long)
    case Gap(end: Long)

  enum Notice:
    case Failed(id: String, name: String, cursor: Long, reason: String)
    case GaveUp(id: String, name: String, cursor: Long, reason: String)

  final case class Flight(
      webhookId: String,
      body: String,
      kind: FlightKind,
      attempts: Int,
      started: Instant,
      next: Instant,
      busy: Boolean,
  )

  final case class Sub(
      id: String,
      principal: String,
      url: String,
      host: String,
      secret: Chunk[Byte],
      delivery: DeliveryHeaders,
      previous: Option[(Chunk[Byte], Instant)],
      name: String,
      arguments: Json.Obj,
      argsKey: String,
      createdAt: Instant,
      until: Instant,
      watermark: Long,
      gap: Boolean,
      failures: Int,
      lastDeliveryAt: Option[Instant],
      lastError: Option[String],
      failedSince: Option[Instant],
      nextRetry: Option[Instant],
      pendingSince: Option[Instant],
      inflight: Option[Flight],
      ephemeral: Boolean,
  )

  final case class Pending(
      principal: String,
      url: String,
      host: String,
      secret: Chunk[Byte],
      delivery: DeliveryHeaders,
      name: String,
      arguments: Json.Obj,
      argsKey: String,
      createdAt: Instant,
      until: Instant,
      watermark: Long,
      truncated: Boolean,
      ephemeral: Boolean,
      nonce: String,
  )

  final case class ChallengeWindow(count: Int, opened: Instant)

  final case class LogState(
      series: Map[String, Series],
      subs: Vector[Sub],
      verified: Set[String],
      challenges: Map[String, ChallengeWindow],
  )

  object LogState:
    val empty: LogState = LogState(Map.empty, Vector.empty, Set.empty, Map.empty)

  enum Prelude:
    case Stop(error: RpcError)
    case Ask(event: ErasedEvent[?, ?], principal: Principal)

  enum SubscribeStep:
    case Failed(error: RpcError)
    case Ready(id: String, truncated: Boolean, refreshed: Boolean)
    case Challenge(pending: Pending)

  final case class Sending(webhookId: String, call: WebhookCall)

  enum Outcome:
    case Ack(reply: DeliveryReply)
    case GiveUp(status: Int)
    case Again(reason: String)
    case Drop

  def housekeep(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      now: Instant,
      policy: TtlPolicy,
      silence: Duration,
  ): LogState =
    val live = state.subs.filter(sub => expiryReason(sub, now, policy, silence).isEmpty).map(dropGrace(_, now))
    decls.foldLeft(state.copy(subs = live)) { (acc, event) =>
      trimOne(acc, event, now)
    }

  /** When the registration ends if nobody unsubscribes: the cap from creation, or sooner when a delivery is still
    * unaccepted. `until` is the lease `renew` moves and is not an ending.
    */
  def expiresAt(sub: Sub, policy: TtlPolicy, silence: Duration): Instant =
    val capAt = plusMillis(sub.createdAt, millis(policy.cap))
    sub.pendingSince.map(since => plusMillis(since, millis(silence))).filter(_.isBefore(capAt)).getOrElse(capAt)

  /** Why a registration ended, when it did not unsubscribe. `None` means it is still live. A passed lease is not a
    * reason.
    */
  def expiryReason(sub: Sub, now: Instant, policy: TtlPolicy, silence: Duration): Option[String] =
    val capAt = plusMillis(sub.createdAt, millis(policy.cap))
    sub.pendingSince match
      case Some(since) if !now.isBefore(plusMillis(since, millis(silence))) => Some("no accepted delivery")
      case _ if !now.isBefore(capAt)                                        => Some("cap")
      case _                                                                => None

  def snapshot(state: LogState): EventSnapshot =
    EventSnapshot(
      state.subs.map { sub =>
        StoredSubscription.trusted(
          sub.id,
          sub.principal,
          sub.url,
          sub.name,
          sub.arguments,
          sub.until,
          sub.secret,
          sub.delivery,
          sub.lastDeliveryAt,
          Some(sub.createdAt),
          sub.watermark,
          sub.lastError,
          sub.nextRetry,
          sub.pendingSince,
        )
      },
      state.series.toVector
        .collect {
          case (name, series) if name.nonEmpty && series.head > 0L => RingHead(name, series.head)
        }
        .sortBy(_.name),
      state.series.toVector
        .flatMap { (name, series) =>
          series.events.map(hit => StoredEvent(name, hit.seq, hit.eventId, hit.at, hit.data))
        }
        .sortBy(event => (event.name, event.seq)),
    )

  /** Rebuild the log from a snapshot. The cursor is the last accepted sequence. A cursor behind the oldest retained
    * body is a gap, and the cursor stays put until that gap is accepted.
    */
  def restore(
      decls: Chunk[ErasedEvent[?, ?]],
      snapshot: EventSnapshot,
      now: Instant,
  ): Either[StoreError, LogState] =
    val heads = snapshot.heads.foldLeft(Map.empty[String, Long]) { (acc, head) =>
      if head.name.isEmpty || head.head < 0L then acc
      else acc.updated(head.name, acc.get(head.name).fold(head.head)(prev => math.max(prev, head.head)))
    }
    val series = seriesFrom(heads, snapshot.journal)
    accept(snapshot.subscriptions, decls, series, now, Vector.empty).map { subs =>
      val verified = subs.map(sub => verifiedKey(sub.principal, sub.url)).toSet
      LogState(series, subs.map(markGap(_, series)), verified, Map.empty)
    }

  /** Move `until` out to `now + by` for every live registration. A non-positive `by` does nothing. An earlier grant is
    * not shortened, and the grant does not pass `createdAt` plus the cap.
    */
  def renew(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      by: Duration,
      now: Instant,
      policy: TtlPolicy,
      silence: Duration,
  ): LogState =
    Try(by.toMillis).toOption.filter(_ > 0L) match
      case None     => state
      case Some(ms) =>
        val kept     = housekeep(state, decls, now, policy, silence)
        val horizon  = plusMillis(now, ms)
        val capMs    = millis(policy.cap)
        val extended = kept.subs.map { sub =>
          val ceiling  = plusMillis(sub.createdAt, capMs)
          val proposed = if horizon.isBefore(ceiling) then horizon else ceiling
          if sub.until.isBefore(proposed) then sub.copy(until = proposed) else sub
        }
        kept.copy(subs = extended)

  private def accept(
      rest: Vector[StoredSubscription],
      decls: Chunk[ErasedEvent[?, ?]],
      series: Map[String, Series],
      now: Instant,
      acc: Vector[Sub],
  ): Either[StoreError, Vector[Sub]] =
    rest.headOption match
      case None         => Right(acc)
      case Some(stored) =>
        acc.find(_.id == stored.id) match
          case Some(prior) if stored.refreshBefore.isBefore(prior.until) =>
            accept(rest.drop(1), decls, series, now, acc)
          case Some(_) =>
            materialize(stored, decls, series, now).flatMap { sub =>
              val replaced = acc.map(item => if item.id == sub.id then sub else item)
              accept(rest.drop(1), decls, series, now, replaced)
            }
          case None =>
            materialize(stored, decls, series, now).flatMap { sub =>
              accept(rest.drop(1), decls, series, now, acc :+ sub)
            }

  private def materialize(
      stored: StoredSubscription,
      decls: Chunk[ErasedEvent[?, ?]],
      series: Map[String, Series],
      now: Instant,
  ): Either[StoreError, Sub] =
    if stored.secret.length < 24 || stored.secret.length > 64 then Left(StoreError.Restore("secret"))
    else
      decls.find(_.name.value == stored.name) match
        case None        => Left(StoreError.Restore("unknown event"))
        case Some(event) =>
          event.arguments(stored.arguments) match
            case Left(_)  => Left(StoreError.Restore("arguments"))
            case Right(_) =>
              WebhookUrl.from(stored.url) match
                case Left(_)    => Left(StoreError.Restore("url"))
                case Right(url) =>
                  val host = url.host
                  if host.isEmpty then Left(StoreError.Restore("url"))
                  else
                    val ring   = series.getOrElse(stored.name, Series(0L, Vector.empty))
                    val cursor = math.min(math.max(stored.cursor, 0L), ring.head)
                    Right(
                      Sub(
                        stored.id,
                        stored.principal,
                        url.value,
                        host,
                        stored.secret,
                        stored.headers,
                        None,
                        stored.name,
                        stored.arguments,
                        CanonicalJson(stored.arguments),
                        stored.createdAt.getOrElse(now),
                        stored.refreshBefore,
                        cursor,
                        gap = false,
                        failures = 0,
                        lastDeliveryAt = stored.lastDeliveryAt,
                        lastError = stored.lastError,
                        failedSince = None,
                        nextRetry = stored.nextRetry,
                        pendingSince = stored.pendingSince,
                        inflight = None,
                        ephemeral = event.replay == Replay.Ephemeral,
                      )
                    )

  def prelude(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      request: ClientRequest.SubscribeEvents,
      who: Option[Principal],
      now: Instant,
      policy: TtlPolicy,
      silence: Duration,
  ): (LogState, Prelude) =
    val kept = housekeep(state, decls, now, policy, silence)
    lookup(decls, request.name, request.arguments) match
      case Left(error)  => (kept, Prelude.Stop(error))
      case Right(event) =>
        who match
          case None            => (kept, Prelude.Stop(RpcError.Forbidden(None)))
          case Some(principal) => (kept, Prelude.Ask(event, principal))

  def granted(
      state: LogState,
      policy: TtlPolicy,
      verification: VerificationPolicy,
      event: ErasedEvent[?, ?],
      principal: Principal,
      request: ClientRequest.SubscribeEvents,
      allowed: Boolean,
      nonce: String,
      now: Instant,
  ): (LogState, SubscribeStep) =
    if !allowed then (state, SubscribeStep.Failed(RpcError.Forbidden(None)))
    else
      checked(event, request) match
        case Left(error)          => (state, SubscribeStep.Failed(error))
        case Right((url, secret)) =>
          val argsKey = CanonicalJson(request.arguments)
          val until   = plusMillis(now, grantMillis(request.ttl, policy))
          findKey(state, principal.value, url.value, event.name.value, argsKey) match
            case Some(existing) =>
              val next = refresh(state, existing, secret.bytes, request.headers, until, now, policy)
              (next, SubscribeStep.Ready(existing.id, truncated = existing.gap, refreshed = true))
            case None if state.subs.length >= policy.maxSubscriptions =>
              (state, SubscribeStep.Failed(RpcError.ResourceExhausted("subscriptions", Some(policy.maxSubscriptions))))
            case None =>
              val located = position(seriesOf(state, event.name.value), request.cursor, request.maxAgeMs, now)
              val pending = Pending(
                principal.value,
                url.value,
                url.host,
                secret.bytes,
                request.headers,
                event.name.value,
                request.arguments,
                argsKey,
                now,
                until,
                located.watermark,
                located.truncated,
                ephemeral = event.replay == Replay.Ephemeral,
                nonce,
              )
              val known = state.verified.contains(verifiedKey(principal.value, url.value))
              if known || verification == VerificationPolicy.Skip then
                val (inserted, id) = insert(state, pending)
                (inserted, SubscribeStep.Ready(id, pending.truncated, refreshed = false))
              else
                admitChallenge(state, url.host, policy, now) match
                  case Left(error) => (state, SubscribeStep.Failed(error))
                  case Right(next) => (next, SubscribeStep.Challenge(pending))

  def commit(
      state: LogState,
      policy: TtlPolicy,
      pending: Pending,
      now: Instant,
  ): Either[RpcError, (LogState, String, Boolean)] =
    findKey(state, pending.principal, pending.url, pending.name, pending.argsKey) match
      case Some(existing) =>
        val until = pending.until
        val next  = refresh(state, existing, pending.secret, pending.delivery, until, now, policy).copy(
          verified = state.verified + verifiedKey(pending.principal, pending.url)
        )
        Right((next, existing.id, true))
      case None if state.subs.length >= policy.maxSubscriptions =>
        Left(RpcError.ResourceExhausted("subscriptions", Some(policy.maxSubscriptions)))
      case None =>
        val (inserted, id) = insert(state, pending)
        Right((inserted.copy(verified = inserted.verified + verifiedKey(pending.principal, pending.url)), id, false))

  def unsubscribe(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      principal: Principal,
      request: ClientRequest.UnsubscribeEvents,
      now: Instant,
      policy: TtlPolicy,
      silence: Duration,
  ): (LogState, Either[RpcError, Json.Obj]) =
    val kept = housekeep(state, decls, now, policy, silence)
    lookup(decls, request.name, request.arguments) match
      case Left(error) => (kept, Left(error))
      case Right(_)    =>
        WebhookUrl.from(request.url) match
          case Left(error) => (kept, Left(RpcError.InvalidParams(urlMessage(error))))
          case Right(url)  =>
            val argsKey = CanonicalJson(request.arguments)
            findKey(kept, principal.value, url.value, request.name.value, argsKey) match
              case None      => (kept, Left(RpcError.NotFound(Some("subscription"))))
              case Some(sub) =>
                (kept.copy(subs = kept.subs.filterNot(_.id == sub.id)), Right(Json.Obj()))

  def poll(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      event: ErasedEvent[?, ?],
      request: ClientRequest.PollEvents,
      now: Instant,
      policy: TtlPolicy,
      silence: Duration,
  ): (LogState, Either[RpcError, Json.Obj]) =
    val kept = housekeep(state, decls, now, policy, silence)
    if !event.supports(Delivery.Poll) then (kept, Left(unsupported("poll")))
    else
      val body =
        if event.replay == Replay.Ephemeral then polled(Chunk.empty, None, truncated = false, hasMore = false)
        else
          val series = seriesOf(kept, event.name.value)
          request.cursor match
            case None =>
              polled(Chunk.empty, Some(series.head.toString), truncated = false, hasMore = false)
            case Some(_) =>
              val start = position(series, request.cursor, request.maxAgeMs, now)
              val limit = request.maxEvents.filter(_ > 0).getOrElse(Batch)
              val scan  = takeMatches(
                series.events.filter(_.seq > start.watermark),
                event,
                request.arguments,
                start.watermark,
                limit,
              )
              polled(scan.events, Some(scan.scanned.toString), start.truncated, scan.hasMore)
      (kept, Right(body))

  def list(decls: Chunk[ErasedEvent[?, ?]], cursor: Option[String]): Json.Obj =
    cursor match
      case Some(_) => Json.Obj("events" -> Json.Arr())
      case None    => Json.Obj("events" -> Json.Arr(decls.map(described)))

  def append(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      name: EventName,
      eventId: EventId,
      data: Json,
      at: Instant,
      now: Instant,
      policy: TtlPolicy,
      silence: Duration,
  ): Either[EmitError, LogState] =
    decls.find(_.name == name) match
      case None        => Left(EmitError.Unknown(name))
      case Some(event) =>
        if !event.payload(data) then Left(EmitError.Undecodable(name))
        else
          val kept   = housekeep(state, decls, now, policy, silence)
          val series = seriesOf(kept, name.value)
          val seq    = series.head + 1
          val next   = Series(seq, series.events :+ Occurred(seq, eventId.value, at, data))
          Right(trimOne(kept.copy(series = kept.series.updated(name.value, next)), event, now))

  def claim(
      state: LogState,
      policy: TtlPolicy,
      decls: Chunk[ErasedEvent[?, ?]],
      subId: String,
      token: String,
      now: Instant,
      allowed: Boolean,
  ): (LogState, Option[Sending], Chunk[Notice]) =
    state.subs.find(_.id == subId) match
      case None      => (state, None, Chunk.empty)
      case Some(sub) =>
        sub.inflight match
          case Some(flight) if flight.busy => (state, None, Chunk.empty)
          case Some(_) if !allowed         =>
            val paused = pause(sub, now)
            (applySub(state, paused), None, Chunk.empty)
          case Some(flight) if flight.next.isAfter(now)        => (state, None, Chunk.empty)
          case Some(flight) if abandonDue(flight, policy, now) =>
            val reason                = sub.lastError.getOrElse("attempts")
            val failed                = giveUp(sub, flight, now, Some(reason))
            val note                  = Notice.GaveUp(sub.id, sub.name, sub.watermark, reason)
            val (next, sending, more) =
              claim(applySub(state, failed), policy, decls, subId, token, now, allowed)
            (next, sending, note +: more)
          case Some(flight) =>
            val retried = flight.copy(attempts = flight.attempts + 1, busy = true)
            val next    = sub.copy(inflight = Some(retried))
            (applySub(state, next), sendOf(next, now), Chunk.empty)
          case None if sub.nextRetry.exists(_.isAfter(now)) => (state, None, Chunk.empty)
          case None if !allowed                             =>
            val paused = pause(sub, now)
            (applySub(state, paused), None, Chunk.empty)
          case None if sub.gap && !sub.ephemeral => openGap(state, sub, token, now)
          case None                              => openNext(state, decls, sub, token, now)

  def settle(
      state: LogState,
      policy: TtlPolicy,
      subId: String,
      webhookId: String,
      outcome: Outcome,
      now: Instant,
  ): (LogState, Chunk[Notice]) =
    state.subs.find(_.id == subId) match
      case None      => (state, Chunk.empty)
      case Some(sub) =>
        sub.inflight match
          case Some(flight) if flight.webhookId == webhookId =>
            outcome match
              case Outcome.Ack(_)         => (applySub(state, acceptFlight(sub, flight, now)), Chunk.empty)
              case Outcome.GiveUp(status) =>
                val reason = httpCategory(status)
                noted(
                  state,
                  giveUp(sub, flight, now, Some(reason)),
                  Notice.GaveUp(sub.id, sub.name, sub.watermark, reason),
                )
              case Outcome.Again(reason) if abandonDue(flight, policy, now) =>
                noted(
                  state,
                  giveUp(sub, flight, now, Some(reason)),
                  Notice.GaveUp(sub.id, sub.name, sub.watermark, reason),
                )
              case Outcome.Again(reason) =>
                noted(state, retry(sub, flight, now, reason), Notice.Failed(sub.id, sub.name, sub.watermark, reason))
              case Outcome.Drop =>
                noted(
                  state,
                  giveUp(sub, flight, now, Some("rejected")),
                  Notice.GaveUp(sub.id, sub.name, sub.watermark, "rejected"),
                )
          case _ => (state, Chunk.empty)

  private def noted(state: LogState, sub: Sub, notice: Notice): (LogState, Chunk[Notice]) =
    (applySub(state, sub), Chunk(notice))

  private def openGap(
      state: LogState,
      sub: Sub,
      token: String,
      now: Instant,
  ): (LogState, Option[Sending], Chunk[Notice]) =
    gapRange(sub, seriesOf(state, sub.name)) match
      case None =>
        (applySub(state, sub.copy(gap = false)), None, Chunk.empty)
      case Some((from, to)) =>
        val opened = openFlight(sub, gapFlight(sub, from, to, token, now), now)
        (applySub(state, opened), sendOf(opened, now), Chunk.empty)

  private def openNext(
      state: LogState,
      decls: Chunk[ErasedEvent[?, ?]],
      sub: Sub,
      token: String,
      now: Instant,
  ): (LogState, Option[Sending], Chunk[Notice]) =
    decls.find(_.name.value == sub.name) match
      case None        => (state, None, Chunk.empty)
      case Some(event) =>
        val rest      = seriesOf(state, sub.name).events.filter(_.seq > sub.watermark)
        val (_, tail) = spanMismatch(rest, event, sub.arguments)
        tail.headOption match
          case None      => (state, None, Chunk.empty)
          case Some(hit) =>
            val opened = openFlight(sub, occurrenceFlight(sub, hit, token, now), now)
            (applySub(state, opened), sendOf(opened, now), Chunk.empty)

  def clearBusy(state: LogState, subId: String, webhookId: String): LogState =
    state.subs.find(_.id == subId) match
      case Some(sub) =>
        sub.inflight match
          case Some(flight) if flight.webhookId == webhookId && flight.busy =>
            applySub(state, sub.copy(inflight = Some(flight.copy(busy = false))))
          case _ => state
      case None => state

  def outcomeOf(fault: DeliveryFault): Outcome =
    fault match
      case DeliveryFault.ConnectionRefused => Outcome.Again(CallbackFailure.ConnectionRefused.wire)
      case DeliveryFault.TimedOut          => Outcome.Again(CallbackFailure.Timeout.wire)
      case DeliveryFault.Tls               => Outcome.Again(CallbackFailure.TlsError.wire)
      case DeliveryFault.Rejected          => Outcome.Drop
      case DeliveryFault.Unavailable       => Outcome.Drop

  def outcomeOf(reply: DeliveryReply): Outcome =
    reply.status match
      case status if status >= 200 && status < 300 => Outcome.Ack(reply)
      case 410 | 413                               => Outcome.GiveUp(reply.status)
      case status                                  => Outcome.Again(httpCategory(status))

  def challengeCall(pending: Pending, now: Instant): WebhookCall =
    val body = Json.Obj("type" -> Json.Str("verification"), "challenge" -> Json.Str(pending.nonce)).toJson
    val id   = s"msg_verification_${pending.nonce}"
    signed(pending.url, id, body, Chunk(pending.secret), Some(subscriptionId(pending)), pending.delivery, now)

  def challengeResult(reply: DeliveryReply, nonce: String): Either[RpcError, Unit] =
    if reply.status < 200 || reply.status >= 300 then Left(RpcError.CallbackEndpointError(statusReason(reply.status)))
    else if Digests.sameBytes(Digests.utf8(reply.body.trim), Digests.utf8(nonce)) then Right(())
    else Left(RpcError.CallbackEndpointError(CallbackFailure.ChallengeFailed))

  def challengeFault(fault: DeliveryFault): RpcError =
    fault match
      case DeliveryFault.Rejected          => RpcError.InvalidParams("callback address is not globally routable")
      case DeliveryFault.ConnectionRefused => RpcError.CallbackEndpointError(CallbackFailure.ConnectionRefused)
      case DeliveryFault.TimedOut          => RpcError.CallbackEndpointError(CallbackFailure.Timeout)
      case DeliveryFault.Tls               => RpcError.CallbackEndpointError(CallbackFailure.TlsError)
      case DeliveryFault.Unavailable       => RpcError.Internal("webhook transport is unavailable")

  def subscribeResult(
      sub: Sub,
      truncated: Boolean,
      refreshed: Boolean,
      policy: TtlPolicy,
      silence: Duration,
  ): Json.Obj =
    val cursor = if sub.ephemeral then Json.Null else Json.Str(sub.watermark.toString)
    val base   = Chunk(
      "id"            -> Json.Str(sub.id),
      "refreshBefore" -> Json.Str(sub.until.toString),
      "cursor"        -> cursor,
      "truncated"     -> Json.Bool(truncated),
    )
    val status =
      if refreshed then Chunk("deliveryStatus" -> deliveryStatus(sub, policy, silence)) else Chunk.empty
    Json.Obj(base ++ status)

  def subOf(state: LogState, id: String): Option[Sub] = state.subs.find(_.id == id)

  private def lookup(
      decls: Chunk[ErasedEvent[?, ?]],
      name: EventName,
      arguments: Json.Obj,
  ): Either[RpcError, ErasedEvent[?, ?]] =
    decls.find(_.name == name) match
      case None        => Left(RpcError.NotFound(Some("event")))
      case Some(event) => event.arguments(arguments).map(_ => event)

  private def checked(
      event: ErasedEvent[?, ?],
      request: ClientRequest.SubscribeEvents,
  ): Either[RpcError, (WebhookUrl, WebhookSecret)] =
    if !event.supports(Delivery.Webhook) then Left(unsupported("webhook"))
    else
      WebhookUrl.from(request.url) match
        case Left(error) => Left(RpcError.InvalidParams(urlMessage(error)))
        case Right(url)  =>
          WebhookSecret.from(request.secret) match
            case Left(_)       => Left(RpcError.InvalidParams(secretMessage))
            case Right(secret) => Right((url, secret))

  private def refresh(
      state: LogState,
      sub: Sub,
      secret: Chunk[Byte],
      delivery: DeliveryHeaders,
      until: Instant,
      now: Instant,
      policy: TtlPolicy,
  ): LogState =
    val grace = now.plusMillis(millis(policy.secretGrace))
    val next  = sub.copy(
      secret = secret,
      delivery = delivery,
      previous = Some((sub.secret, grace)),
      createdAt = now,
      until = until,
      failures = 0,
      failedSince = None,
      nextRetry = None,
    )
    applySub(state, next)

  private def insert(state: LogState, pending: Pending): (LogState, String) =
    val id  = subscriptionId(pending)
    val sub = Sub(
      id,
      pending.principal,
      pending.url,
      pending.host,
      pending.secret,
      pending.delivery,
      None,
      pending.name,
      pending.arguments,
      pending.argsKey,
      pending.createdAt,
      pending.until,
      pending.watermark,
      gap = false,
      failures = 0,
      lastDeliveryAt = None,
      lastError = None,
      failedSince = None,
      nextRetry = None,
      pendingSince = None,
      inflight = None,
      ephemeral = pending.ephemeral,
    )
    (state.copy(subs = state.subs :+ sub), id)

  private def admitChallenge(
      state: LogState,
      host: String,
      policy: TtlPolicy,
      now: Instant,
  ): Either[RpcError, LogState] =
    val window = millis(policy.challengeWindow)
    state.challenges.get(host) match
      case Some(open) if now.isBefore(open.opened.plusMillis(window)) && open.count >= policy.challengeLimit =>
        Left(RpcError.ResourceExhausted("verification", Some(policy.challengeLimit)))
      case Some(open) if now.isBefore(open.opened.plusMillis(window)) =>
        Right(state.copy(challenges = state.challenges.updated(host, open.copy(count = open.count + 1))))
      case _ =>
        Right(state.copy(challenges = state.challenges.updated(host, ChallengeWindow(1, now))))

  private final case class Located(watermark: Long, truncated: Boolean)

  private def position(series: Series, cursor: Option[String], maxAgeMs: Option[Long], now: Instant): Located =
    cursor match
      case None      => Located(series.head, truncated = false)
      case Some(raw) =>
        parseLong(raw) match
          case None    => Located(series.head, truncated = true)
          case Some(n) =>
            val oldest        = series.events.headOption.map(_.seq).getOrElse(series.head + 1)
            val (base, stale) = if n < oldest - 1 then (oldest - 1, true) else (n, false)
            maxAgeMs match
              case None      => Located(base, stale)
              case Some(age) =>
                val floor   = now.minusMillis(age)
                val waiting = series.events.filter(_.seq > base)
                val tooOld  = waiting.takeWhile(_.at.isBefore(floor))
                tooOld.lastOption match
                  case None       => Located(base, stale)
                  case Some(last) =>
                    val rest = waiting.drop(tooOld.length)
                    rest.headOption match
                      case None    => Located(series.head, truncated = true)
                      case Some(_) => Located(last.seq, truncated = true)

  private final case class Scan(events: Chunk[Json.Obj], scanned: Long, hasMore: Boolean)

  private def takeMatches(
      events: Vector[Occurred],
      event: ErasedEvent[?, ?],
      arguments: Json.Obj,
      start: Long,
      limit: Int,
  ): Scan =
    def loop(rest: Vector[Occurred], got: Chunk[Json.Obj], scanned: Long, room: Int): Scan =
      if room == 0 then Scan(got, scanned, rest.exists(hit => event.matches(arguments, hit.data)))
      else
        rest.headOption match
          case None      => Scan(got, scanned, hasMore = false)
          case Some(hit) =>
            if event.matches(arguments, hit.data) then
              loop(rest.drop(1), got :+ occurrence(event, hit), hit.seq, room - 1)
            else loop(rest.drop(1), got, hit.seq, room)
    loop(events, Chunk.empty, start, limit)

  private def occurrence(event: ErasedEvent[?, ?], hit: Occurred): Json.Obj =
    Json.Obj(
      "eventId"   -> Json.Str(hit.eventId),
      "name"      -> Json.Str(event.name.value),
      "timestamp" -> Json.Str(hit.at.toString),
      "data"      -> hit.data,
    )

  private def polled(events: Chunk[Json.Obj], cursor: Option[String], truncated: Boolean, hasMore: Boolean): Json.Obj =
    Json.Obj(
      "events"     -> Json.Arr(events),
      "cursor"     -> cursor.fold(Json.Null)(Json.Str(_)),
      "truncated"  -> Json.Bool(truncated),
      "hasMore"    -> Json.Bool(hasMore),
      "nextPollMs" -> Json.Num(NextPollMs),
    )

  private def described(event: ErasedEvent[?, ?]): Json.Obj =
    val delivery = Json.Arr(event.modes.map {
      case Delivery.Poll    => Json.Str("poll")
      case Delivery.Webhook => Json.Str("webhook")
    })
    val fields = Chunk(
      "name"          -> Json.Str(event.name.value),
      "inputSchema"   -> event.inputSchema,
      "payloadSchema" -> event.payloadSchema,
      "delivery"      -> delivery,
    ) ++ (if event.description.nonEmpty then Chunk("description" -> Json.Str(event.description)) else Chunk.empty)
    Json.Obj(fields)

  private def trimOne(state: LogState, event: ErasedEvent[?, ?], now: Instant): LogState =
    val name   = event.name.value
    val series = trim(seriesOf(state, name), event.replay, now)
    val oldest = series.events.headOption.map(_.seq)
    val subs   = state.subs.map { sub =>
      if sub.name != name then sub
      else
        val cleared = sub.inflight match
          case Some(flight) =>
            flight.kind match
              case FlightKind.Occurrence(seq) =>
                val gone = oldest match
                  case Some(o) => seq < o
                  case None    => true
                if gone then sub.copy(inflight = None) else sub
              case _ => sub
          case None => sub
        event.replay match
          case Replay.Ephemeral =>
            oldest match
              case Some(o) if o > cleared.watermark + 1    => cleared.copy(watermark = o - 1, gap = false)
              case None if series.head > cleared.watermark => cleared.copy(watermark = series.head, gap = false)
              case _                                       => cleared
          case Replay.Window(_, _) =>
            if gapRange(cleared, series).isDefined then cleared.copy(gap = true) else cleared.copy(gap = false)
    }
    state.copy(series = state.series.updated(name, series), subs = subs)

  private def trim(series: Series, replay: Replay, now: Instant): Series =
    val (maxEvents, maxAge) = replay match
      case Replay.Ephemeral        => (Replay.DefaultEvents, Replay.DefaultAge)
      case Replay.Window(max, age) => (max, age)
    val floor = now.minusMillis(millis(maxAge))
    val fresh = series.events.filterNot(_.at.isBefore(floor))
    val kept  = if fresh.length <= maxEvents then fresh else fresh.takeRight(maxEvents)
    series.copy(events = kept)

  private def spanMismatch(
      events: Vector[Occurred],
      event: ErasedEvent[?, ?],
      arguments: Json.Obj,
  ): (Vector[Occurred], Vector[Occurred]) =
    val skipped = events.takeWhile(hit => !event.matches(arguments, hit.data))
    (skipped, events.drop(skipped.length))

  private def openFlight(sub: Sub, flight: Flight, now: Instant): Sub =
    sub.copy(inflight = Some(flight.copy(started = now, next = now, attempts = 1, busy = true)))

  private def occurrenceFlight(sub: Sub, hit: Occurred, token: String, now: Instant): Flight =
    val cursor = if sub.ephemeral then Json.Null else Json.Str(sub.watermark.toString)
    val body   = Json
      .Obj(
        "eventId"   -> Json.Str(hit.eventId),
        "name"      -> Json.Str(sub.name),
        "timestamp" -> Json.Str(hit.at.toString),
        "data"      -> hit.data,
        "cursor"    -> cursor,
      )
      .toJson
    Flight(s"msg_$token", body, FlightKind.Occurrence(hit.seq), 1, now, now, busy = true)

  private def gapFlight(sub: Sub, from: Long, to: Long, token: String, now: Instant): Flight =
    val cursor = if sub.ephemeral then Json.Null else Json.Str(sub.watermark.toString)
    val body   = Json
      .Obj(
        "type"   -> Json.Str("gap"),
        "from"   -> Json.Str(from.toString),
        "to"     -> Json.Str(to.toString),
        "cursor" -> cursor,
      )
      .toJson
    Flight(s"msg_gap_$token", body, FlightKind.Gap(to), 1, now, now, busy = true)

  private def sendOf(sub: Sub, now: Instant): Option[Sending] =
    sub.inflight.filter(_.busy).map { flight =>
      val secrets =
        Chunk(sub.secret) ++ Chunk.fromIterable(sub.previous.filter((_, until) => until.isAfter(now)).map(_._1))
      Sending(
        flight.webhookId,
        signed(sub.url, flight.webhookId, flight.body, secrets, Some(sub.id), sub.delivery, now),
      )
    }

  private def signed(
      url: String,
      webhookId: String,
      body: String,
      secrets: Chunk[Chunk[Byte]],
      subId: Option[String],
      delivery: DeliveryHeaders,
      now: Instant,
  ): WebhookCall =
    val stamp     = now.getEpochSecond
    val signature = WebhookSigner.header(webhookId, stamp, body, secrets)
    val headers   = Chunk(
      "webhook-id"        -> webhookId,
      "webhook-timestamp" -> stamp.toString,
      "webhook-signature" -> signature,
      "content-type"      -> "application/json",
    ) ++ Chunk.fromIterable(subId.map(id => "X-MCP-Subscription-Id" -> id))
    WebhookCall(url, headers, body, delivery)

  private def acceptFlight(sub: Sub, flight: Flight, now: Instant): Sub =
    val moved = flight.kind match
      case FlightKind.Gap(end)        => sub.copy(watermark = end, gap = false)
      case FlightKind.Occurrence(seq) => sub.copy(watermark = seq)
    moved.copy(
      inflight = None,
      failures = 0,
      lastError = None,
      failedSince = None,
      lastDeliveryAt = Some(now),
      nextRetry = None,
      pendingSince = None,
    )

  private def retry(sub: Sub, flight: Flight, now: Instant, reason: String): Sub =
    sub.copy(
      inflight = Some(flight.copy(busy = false, next = plusMillis(now, backoffMillis(flight.attempts)))),
      lastError = Some(reason),
      failedSince = sub.failedSince.orElse(Some(now)),
      pendingSince = sub.pendingSince.orElse(Some(now)),
    )

  private def giveUp(sub: Sub, flight: Flight, now: Instant, category: Option[String]): Sub =
    val keepGap = flight.kind match
      case FlightKind.Gap(_) => true
      case _                 => sub.gap
    sub.copy(
      inflight = None,
      gap = keepGap,
      lastError = category.orElse(sub.lastError),
      nextRetry = Some(plusMillis(now, backoffMillis(math.max(flight.attempts, 1)))),
      pendingSince = sub.pendingSince.orElse(Some(now)),
      failedSince = sub.failedSince.orElse(Some(now)),
      failures = sub.failures + 1,
    )

  private def pause(sub: Sub, now: Instant): Sub =
    val waiting = sub.nextRetry.exists(_.isAfter(now))
    if waiting then sub.copy(inflight = None)
    else
      sub.copy(
        inflight = None,
        nextRetry = Some(plusMillis(now, backoffMillis(math.max(sub.failures, 1)))),
      )

  private def abandonDue(flight: Flight, policy: TtlPolicy, now: Instant): Boolean =
    flight.attempts >= policy.maxAttempts || !now.isBefore(flight.started.plusMillis(millis(policy.retryWindow)))

  private def backoffMillis(attempts: Int): Long =
    val shift = math.min(math.max(attempts - 1, 0), 4)
    1000L << shift

  private def applySub(state: LogState, sub: Sub): LogState =
    state.copy(subs = state.subs.map(current => if current.id == sub.id then sub else current))

  private def dropGrace(sub: Sub, now: Instant): Sub =
    sub.copy(previous = sub.previous.filter((_, until) => until.isAfter(now)))

  private def deliveryStatus(sub: Sub, policy: TtlPolicy, silence: Duration): Json.Obj =
    val expiry = expiresAt(sub, policy, silence)
    val retry  = sub.nextRetry.orElse(sub.inflight.filter(!_.busy).map(_.next))
    val cursor = if sub.ephemeral then Json.Null else Json.Str(sub.watermark.toString)
    Json.Obj(
      Chunk(
        "lastAcceptedCursor" -> cursor,
        "expiry"             -> Json.Str(expiry.toString),
      ) ++
        Chunk.fromIterable(sub.lastError.map(reason => "lastError" -> Json.Str(reason))) ++
        Chunk.fromIterable(retry.map(at => "nextRetry" -> Json.Str(at.toString)))
    )

  private def seriesFrom(heads: Map[String, Long], journal: Vector[StoredEvent]): Map[String, Series] =
    val names = heads.keySet ++ journal.map(_.name).filter(_.nonEmpty)
    names.map { name =>
      val rows   = journal.filter(event => event.name == name && event.seq > 0L && event.eventId.nonEmpty).sortBy(_.seq)
      val unique = rows.foldLeft(Vector.empty[StoredEvent]) { (acc, row) =>
        acc.lastOption match
          case Some(prev) if prev.seq == row.seq => acc.dropRight(1) :+ row
          case _                                 => acc :+ row
      }
      val events = unique.map(row => Occurred(row.seq, row.eventId, row.at, row.data))
      val head   = math.max(heads.getOrElse(name, 0L), events.lastOption.fold(0L)(_.seq))
      name -> Series(head, events)
    }.toMap

  private def markGap(sub: Sub, series: Map[String, Series]): Sub =
    if sub.ephemeral then sub
    else
      val ring = series.getOrElse(sub.name, Series(0L, Vector.empty))
      if gapRange(sub, ring).isDefined then sub.copy(gap = true) else sub

  private def gapRange(sub: Sub, series: Series): Option[(Long, Long)] =
    val from = sub.watermark + 1L
    val to   = series.events.headOption match
      case Some(oldest) if oldest.seq > from => Some(oldest.seq - 1L)
      case None if series.head >= from       => Some(series.head)
      case _                                 => None
    to.filter(end => end >= from).map(end => (from, end))

  private def plusMillis(at: Instant, ms: Long): Instant =
    Try(at.plusMillis(ms)).getOrElse(at)

  private def seriesOf(state: LogState, name: String): Series =
    state.series.getOrElse(name, Series(0L, Vector.empty))

  private def findKey(state: LogState, principal: String, url: String, name: String, argsKey: String): Option[Sub] =
    state.subs.find(sub => sub.principal == principal && sub.url == url && sub.name == name && sub.argsKey == argsKey)

  private def subscriptionId(pending: Pending): String =
    idOf(pending.principal, pending.url, pending.name, pending.argsKey)

  private def idOf(principal: String, url: String, name: String, argsKey: String): String =
    val digest = Digests.sha256(Digests.utf8(s"$principal\n$url\n$name\n$argsKey"))
    "sub_" + Digests.hex(digest.take(16))

  private def verifiedKey(principal: String, url: String): String = s"$principal\n$url"

  private def grantMillis(ttl: TtlRequest, policy: TtlPolicy): Long =
    val floor = millis(policy.floor)
    val cap   = millis(policy.cap)
    val raw   = ttl match
      case TtlRequest.Absent     => millis(policy.default)
      case TtlRequest.Unbounded  => cap
      case TtlRequest.Millis(ms) => ms
    math.max(floor, math.min(cap, raw))

  private def millis(duration: Duration): Long =
    Try(duration.toMillis).toOption.filter(_ > 0).getOrElse(1L)

  private def parseLong(raw: String): Option[Long] =
    if raw.isEmpty || raw.exists(c => c < '0' || c > '9') then None
    else raw.toLongOption

  private def httpCategory(status: Int): String =
    if status >= 500 then CallbackFailure.Http5xx.wire else CallbackFailure.Http4xx.wire

  private def statusReason(status: Int): CallbackFailure =
    if status >= 500 then CallbackFailure.Http5xx else CallbackFailure.Http4xx

  private def unsupported(mode: String): RpcError =
    RpcError.Unsupported(Json.Obj("feature" -> Json.Str("deliveryMode"), "value" -> Json.Str(mode)))

  private val secretMessage = "callback secret must be whsec_ and standard base64 of 24 to 64 bytes"

  private def urlMessage(error: WebhookUrlError): String =
    error match
      case WebhookUrlError.NotRoutable                        => "callback address is not globally routable"
      case WebhookUrlError.NotHttps                           => "callback url must be https"
      case WebhookUrlError.UserInfo                           => "callback url must not contain userinfo"
      case WebhookUrlError.Malformed | WebhookUrlError.NoHost => "callback url is not valid"
end EventLog
