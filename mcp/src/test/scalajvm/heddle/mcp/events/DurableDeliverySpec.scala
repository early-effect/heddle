package heddle.mcp.events

import heddle.*
import heddle.mcp.Mcp
import heddle.mcp.protocol.{ClientRequest, DeliveryHeaders, EventName, RpcError, TtlRequest}
import slayer.*
import zio.*
import zio.durationInt
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.Base64
import scala.jdk.CollectionConverters.*

final case class SessionFilter(session: Option[String]) derives Schema, JsonCodec
final case class SessionNote(session: String, note: String) derives Schema, JsonCodec

/** Lease, cursor, replay, and delivery status. The sender is a stub. No socket is opened. */
object DurableDeliverySpec extends ZIOSpecDefault:
  private val Start  = Instant.parse("2026-12-05T14:00:00Z")
  private val Url    = "https://hooks.example/events"
  private val Secret = "whsec_" + Base64.getEncoder.encodeToString(Array.fill(32)(4.toByte))
  private val Name   = EventName("session.note")

  private val policy: TtlPolicy = TtlPolicy.sanitize(
    TtlPolicy.default.copy(floor = 1.second, default = 30.seconds, cap = 1.minute)
  )

  private val shortSilence: ConfigProvider =
    ConfigProvider.fromMap(Map("heddle.events.noAcceptedDelivery" -> "PT2S"))

  private def server(
      replay: Replay = Replay.default,
      open: UIO[Boolean] = ZIO.succeed(true),
  ): Either[NonEmptyChunk[heddle.mcp.McpBuildError], Mcp[Events.Env]] =
    Mcp
      .from(Api("Shop", "1.0.0"))
      .flatMap {
        _.event[SessionFilter, SessionNote]("session.note", "A note for a session").using(
          NonEmptyChunk(Delivery.Webhook),
          replay,
        )((filter, note) => filter.session.forall(_ == note.session))
      }
      .map(
        _.principal(_ => ZIO.succeed(Some(Principal("grok"))))
          .eventPolicy(policy)
          .verificationPolicy(VerificationPolicy.Skip)
          .authorize((_, _, _) => open)
      )

  private def run[A](
      mcp: Mcp[Events.Env],
      provider: ConfigProvider = ConfigProvider.fromMap(Map.empty),
      path: Option[Path] = None,
  )(program: ZIO[Events.Env & Stubbed[WebhookTransport], Any, A]): ZIO[Any, Any, A] =
    val layer = path match
      case None       => mcp.eventsLayer
      case Some(file) => mcp.eventsLayer(SubscriptionStore.file(file.toString, 32))
    program.provide(layer ++ stubbed[WebhookTransport]).withConfigProvider(provider)

  private def arguments(session: Option[String]): Json.Obj =
    session match
      case None     => Json.Obj()
      case Some(id) => Json.Obj("session" -> Json.Str(id))

  private def subscribe(session: Option[String]): URIO[Events.Env, Either[RpcError, Json.Obj]] =
    ZIO.serviceWithZIO[Events](
      _.subscribe(
        Some(Principal("grok")),
        ClientRequest.SubscribeEvents(
          Name,
          arguments(session),
          Url,
          Secret,
          None,
          None,
          TtlRequest.Absent,
          DeliveryHeaders.empty,
        ),
      )
    )

  private def unsubscribe(session: Option[String]): URIO[Events.Env, Either[RpcError, Json.Obj]] =
    ZIO.serviceWithZIO[Events](
      _.unsubscribe(
        Some(Principal("grok")),
        ClientRequest.UnsubscribeEvents(Name, arguments(session), Url),
      )
    )

  private def emit(session: String, note: String): ZIO[Events.Env, Any, Unit] =
    for
      at   <- Clock.instant
      name <- ZIO.fromEither(EventId.from(note))
      _    <- Events.publish(Name, name, SessionNote(session, note), at)
    yield ()

  private def text(obj: Json.Obj, key: String): Option[String] =
    obj.get(key).collect { case Json.Str(value) => value }

  private def statusOf(obj: Json.Obj): Option[Json.Obj] =
    obj.get("deliveryStatus").collect { case status: Json.Obj => status }

  private def scratch: ZIO[Scope, Throwable, Path] =
    ZIO.acquireRelease(
      ZIO.attempt {
        val root = Path.of("target")
        Files.createDirectories(root)
        Files.createTempDirectory(root, "durable-delivery")
      }
    )(root => ZIO.attempt(deleteTree(root)).catchAll(_ => ZIO.unit))

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val walked = Files.walk(root)
      try
        val paths = walked.iterator.asScala.toVector.sortBy(_.getNameCount)(using Ordering[Int].reverse)
        paths.foreach(path => Files.deleteIfExists(path))
      finally walked.close()

  private def readSnap(path: Path): ZIO[Any, Any, EventSnapshot] =
    ZIO
      .attempt(Files.readString(path, StandardCharsets.UTF_8))
      .flatMap(raw => ZIO.fromEither(EventSnapshot.decode(raw)))

  def spec = suite("durable event delivery")(
    test("a missing silence window is 24 hours and a non-positive one is refused") {
      val zero = ConfigProvider.fromMap(Map("heddle.events.noAcceptedDelivery" -> "PT0S"))
      for
        ok    <- ZIO.config(NoAcceptedDelivery.descriptor).withConfigProvider(ConfigProvider.fromMap(Map.empty))
        bad   <- ZIO.config(NoAcceptedDelivery.descriptor).withConfigProvider(zero).flip
        mcp   <- ZIO.fromEither(server()).mapError(_.mkString(","))
        layer <- ZIO
          .service[Events]
          .provide(mcp.eventsLayer)
          .withConfigProvider(zero)
          .either
      yield assertTrue(
        ok.duration == NoAcceptedDelivery.Default,
        bad.toString.contains("positive"),
        layer.isLeft,
      )
    },
    test("renew stops at the cap from creation") {
      ZIO.scoped {
        for
          dir <- scratch
          path = dir.resolve("subscriptions.json")
          mcp <- ZIO.fromEither(server()).mapError(_.mkString(","))
          _   <- TestClock.setTime(Start)
          _   <- run(mcp, path = Some(path)) {
            for
              _ <- stub[WebhookTransport](_.post(any[WebhookCall]))((_: WebhookCall) =>
                ZIO.succeed(DeliveryReply(200, ""))
              )
              _ <- subscribe(Some("live"))
              _ <- TestClock.adjust(30.seconds)
              _ <- Events.renew(1.hour)
            yield ()
          }
          snap <- readSnap(path)
          row = snap.subscriptions.headOption
        yield assertTrue(
          row.exists(_.refreshBefore == Start.plus(1.minute)),
          row.exists(_.createdAt.contains(Start)),
        )
      }
    },
    test("a lapsed grant stays until the cap from creation") {
      ZIO.scoped {
        for
          dir <- scratch
          path = dir.resolve("subscriptions.json")
          mcp <- ZIO.fromEither(server()).mapError(_.mkString(","))
          _   <- TestClock.setTime(Start)
          mid <- run(mcp, path = Some(path)) {
            for
              _ <- stub[WebhookTransport](_.post(any[WebhookCall]))((_: WebhookCall) =>
                ZIO.succeed(DeliveryReply(200, ""))
              )
              _   <- subscribe(None)
              _   <- TestClock.adjust(31.seconds)
              _   <- Events.maintain
              row <- readSnap(path)
              _   <- TestClock.adjust(30.seconds)
              _   <- Events.maintain
            yield row
          }
          end  <- readSnap(path)
          logs <- ZTestLogger.logOutput
        yield assertTrue(
          mid.subscriptions.headOption.exists(sub =>
            sub.createdAt.contains(Start) && sub.refreshBefore == Start.plus(30.seconds)
          ),
          end.subscriptions.isEmpty,
          logs
            .map(_.message())
            .exists(line => line.contains("event subscription expired") && line.contains("reason=cap")),
        )
      }
    },
    test("an unaccepted delivery expires after the silence window and a caught-up registration does not") {
      ZIO.scoped {
        for
          dir <- scratch
          mcp <- ZIO.fromEither(server()).mapError(_.mkString(","))
          failed = dir.resolve("failed.json")
          caught = dir.resolve("caught.json")
          _ <- TestClock.setTime(Start)
          _ <- run(mcp, shortSilence, Some(failed)) {
            for
              _ <- stub[WebhookTransport](_.post(any[WebhookCall]))((_: WebhookCall) =>
                ZIO.succeed(DeliveryReply(500, ""))
              )
              _ <- subscribe(None)
              _ <- emit("live", "m1")
              _ <- TestClock.adjust(2.seconds)
              _ <- Events.maintain
            yield ()
          }
          expired <- readSnap(failed)
          _       <- TestClock.setTime(Start)
          _       <- run(mcp, shortSilence, Some(caught)) {
            for
              _ <- stub[WebhookTransport](_.post(any[WebhookCall]))((_: WebhookCall) =>
                ZIO.succeed(DeliveryReply(200, ""))
              )
              _ <- subscribe(None)
              _ <- emit("live", "m1")
              _ <- TestClock.adjust(2.seconds)
              _ <- Events.maintain
            yield ()
          }
          kept <- readSnap(caught)
          logs <- ZTestLogger.logOutput
        yield assertTrue(
          expired.subscriptions.isEmpty,
          kept.subscriptions.headOption.exists(_.cursor == 1L),
          logs.map(_.message()).exists(line => line.contains("event delivery failed") && line.contains("cursor=0")),
          logs
            .map(_.message())
            .exists(line => line.contains("event subscription expired") && line.contains("no accepted delivery")),
        )
      }
    },
    test("an authorization pause does not start the silence clock") {
      ZIO.scoped {
        for
          dir <- scratch
          path = dir.resolve("subscriptions.json")
          open <- Ref.make(true)
          mcp  <- ZIO.fromEither(server(open = open.get)).mapError(_.mkString(","))
          _    <- TestClock.setTime(Start)
          seen <- run(mcp, shortSilence, Some(path)) {
            for
              calls <- Ref.make(Chunk.empty[WebhookCall])
              _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
                calls.update(_ :+ call).as(DeliveryReply(200, ""))
              }
              _      <- subscribe(Some("caught"))
              _      <- emit("caught", "ok")
              _      <- subscribe(Some("queued"))
              _      <- open.set(false)
              _      <- calls.set(Chunk.empty)
              _      <- emit("queued", "wait")
              _      <- emit("caught", "later")
              _      <- TestClock.adjust(2.seconds)
              _      <- Events.maintain
              posted <- calls.get
            yield posted
          }
          snap <- readSnap(path)
        yield assertTrue(seen.isEmpty, snap.subscriptions.length == 2)
      }
    },
    test("the cursor stays put until the receiver accepts") {
      for
        mcp    <- ZIO.fromEither(server()).mapError(_.mkString(","))
        _      <- TestClock.setTime(Start)
        result <- run(mcp) {
          for
            calls <- Ref.make(Chunk.empty[WebhookCall])
            mode  <- Ref.make(410)
            _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
              calls.update(_ :+ call) *> mode.get.map(status => DeliveryReply(status, ""))
            }
            _        <- subscribe(None)
            _        <- emit("live", "m1")
            refused  <- subscribe(None)
            _        <- mode.set(200)
            _        <- TestClock.adjust(2.seconds)
            _        <- Events.maintain
            accepted <- subscribe(None)
            seen     <- calls.get
          yield (refused, accepted, seen)
        }
      yield
        val (refused, accepted, seen) = result
        val before                    = refused.toOption.flatMap(statusOf)
        val after                     = accepted.toOption.flatMap(statusOf)
        assertTrue(
          before.flatMap(text(_, "lastAcceptedCursor")).contains("0"),
          before.flatMap(text(_, "lastError")).isDefined,
          before.flatMap(text(_, "nextRetry")).isDefined,
          before.flatMap(text(_, "expiry")).isDefined,
          after.flatMap(text(_, "lastAcceptedCursor")).contains("1"),
          seen.exists(_.body.contains("\"eventId\":\"m1\"")),
        )
    },
    test("a restart replays from the last accepted cursor") {
      ZIO.scoped {
        for
          dir <- scratch
          path = dir.resolve("subscriptions.json")
          mcp <- ZIO.fromEither(server()).mapError(_.mkString(","))
          _   <- TestClock.setTime(Start)
          _   <- run(mcp, path = Some(path)) {
            for
              _ <- stub[WebhookTransport](_.post(any[WebhookCall]))((_: WebhookCall) =>
                ZIO.succeed(DeliveryReply(500, ""))
              )
              _ <- subscribe(Some("s1"))
              _ <- emit("s1", "m1")
            yield ()
          }
          replayed <- run(mcp, path = Some(path)) {
            for
              calls <- Ref.make(Chunk.empty[WebhookCall])
              _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
                calls.update(_ :+ call).as(DeliveryReply(200, ""))
              }
              _    <- Events.maintain
              seen <- calls.get
            yield seen
          }
          snap <- readSnap(path)
        yield assertTrue(
          replayed.exists(_.body.contains("\"eventId\":\"m1\"")),
          replayed.forall(!_.body.contains("\"type\":\"gap\"")),
          snap.subscriptions.headOption.exists(_.cursor == 1L),
          snap.journal.exists(event => event.eventId == "m1"),
        )
      }
    },
    test("a journal hole is a gap naming the missing range, and the cursor moves when that gap is accepted") {
      for
        mcp <- ZIO
          .fromEither(server(replay = Replay.Window(2, 10.minutes)))
          .mapError(_.mkString(","))
        _    <- TestClock.setTime(Start)
        seen <- run(mcp) {
          for
            calls <- Ref.make(Chunk.empty[WebhookCall])
            _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
              val status = if call.body.contains("\"eventId\":\"m1\"") then 500 else 200
              calls.update(_ :+ call).as(DeliveryReply(status, ""))
            }
            _   <- subscribe(None)
            _   <- emit("live", "m1")
            _   <- emit("live", "m2")
            _   <- emit("live", "m3")
            got <- calls.get
          yield got
        }
      yield
        val gap = seen.find(_.body.contains("\"type\":\"gap\""))
        assertTrue(
          gap.exists(call => call.body.contains("\"from\":\"1\"") && call.body.contains("\"to\":\"1\"")),
          seen.exists(_.body.contains("\"eventId\":\"m2\"")),
          seen.exists(_.body.contains("\"eventId\":\"m3\"")),
          seen.count(_.body.contains("\"eventId\":\"m1\"")) == 1,
        )
    },
    test("a session filter is kept while that session is not loaded, and a different session is not delivered") {
      ZIO.scoped {
        for
          dir <- scratch
          path = dir.resolve("subscriptions.json")
          open <- Ref.make(true)
          mcp  <- ZIO.fromEither(server(open = open.get)).mapError(_.mkString(","))
          _    <- TestClock.setTime(Start)
          _    <- run(mcp, path = Some(path)) {
            for
              _ <- stub[WebhookTransport](_.post(any[WebhookCall]))((_: WebhookCall) =>
                ZIO.succeed(DeliveryReply(500, ""))
              )
              _ <- subscribe(Some("s1"))
              _ <- emit("s1", "m1")
            yield ()
          }
          _      <- open.set(false)
          paused <- run(mcp, path = Some(path)) {
            for
              calls <- Ref.make(Chunk.empty[WebhookCall])
              _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
                calls.update(_ :+ call).as(DeliveryReply(200, ""))
              }
              _     <- TestClock.adjust(2.seconds)
              _     <- Events.maintain
              seen  <- calls.get
              snap  <- readSnap(path)
              _     <- open.set(true)
              _     <- calls.set(Chunk.empty)
              _     <- TestClock.adjust(2.seconds)
              _     <- Events.maintain
              later <- calls.get
            yield (seen, snap.subscriptions.map(_.id), later)
          }
          filtered <- run(mcp) {
            for
              calls <- Ref.make(Chunk.empty[WebhookCall])
              _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
                calls.update(_ :+ call).as(DeliveryReply(200, ""))
              }
              _    <- subscribe(Some("live"))
              _    <- emit("gone", "dead")
              _    <- emit("live", "alive")
              seen <- calls.get
            yield seen
          }
        yield
          val (pausedCalls, ids, resumed) = paused
          assertTrue(
            pausedCalls.isEmpty,
            ids.exists(_.startsWith("sub_")),
            resumed.exists(_.body.contains("\"eventId\":\"m1\"")),
            !filtered.exists(_.body.contains("\"eventId\":\"dead\"")),
            filtered.exists(_.body.contains("\"eventId\":\"alive\"")),
          )
      }
    },
    test("unsubscribe removes the registration") {
      for
        mcp  <- ZIO.fromEither(server()).mapError(_.mkString(","))
        _    <- TestClock.setTime(Start)
        seen <- run(mcp) {
          for
            calls <- Ref.make(Chunk.empty[WebhookCall])
            _     <- stub[WebhookTransport](_.post(any[WebhookCall])) { (call: WebhookCall) =>
              calls.update(_ :+ call).as(DeliveryReply(200, ""))
            }
            _   <- subscribe(None)
            _   <- unsubscribe(None)
            _   <- emit("live", "m1")
            got <- calls.get
          yield got
        }
      yield assertTrue(seen.isEmpty)
    },
  )
end DurableDeliverySpec
