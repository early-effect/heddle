package heddle.mcp

import heddle.mcp.protocol.{Message, Notifications}
import heddle.mcp.server.{ResourceSession, SessionHub}
import zio.*
import zio.json.ast.Json
import zio.test.*

object ResourceSessionSpec extends ZIOSpecDefault:
  private val uri                           = "notes://board"
  private val updated: Message.Notification =
    Message.Notification(Notifications.ResourceUpdated, Json.Obj("uri" -> Json.Str(uri)))

  private def lease(acquired: Ref[Int], released: Ref[Int]): ZIO[Scope, ResourceAccessError, Unit] =
    ZIO.acquireRelease(acquired.update(_ + 1))(_ => released.update(_ + 1))

  private def open(hub: SessionHub): ZIO[Scope, Nothing, Unit] =
    ZIO.acquireRelease(hub.open("session"))(_ => hub.close("session"))

  def spec =
    val tests = suite("resource session lifecycle")(
      test("disconnect releases subscriptions before a later listener attaches") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            _        <- hub.subscribe("session", uri)
            _        <- ZIO.scoped(hub.attach("session"))
            queue    <- hub.attach("session")
            _        <- hub.publish(updated, Some(uri))
            received <- queue.poll
          yield assertTrue(received.isEmpty)
        }
      },
      test("duplicate subscribe acquires once, the first detach retains, and the last detach releases") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            acquired <- Ref.make(0)
            released <- Ref.make(0)
            _        <- open(hub)
            _        <- hub.subscribe("session", uri, lease(acquired, released))
            _        <- hub.subscribe("session", uri, lease(acquired, released))
            first    <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
            second   <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
            _        <- hub.attach("session").provideEnvironment(ZEnvironment[Scope](first))
            queue    <- hub.attach("session").provideEnvironment(ZEnvironment[Scope](second))
            _        <- first.close(Exit.unit)
            retained <- released.get
            _        <- hub.publish(updated, Some(uri))
            heard    <- queue.poll
            _        <- second.close(Exit.unit)
            freed    <- released.get
            _        <- hub.subscribe("session", uri, lease(acquired, released))
            _        <- hub.unsubscribe("session", uri)
            _        <- hub.subscribe("session", uri, lease(acquired, released))
            _        <- hub.close("session")
            count    <- acquired.get
            closed   <- released.get
          yield assertTrue(retained == 0, heard.contains(updated), freed == 1, count == 3, closed == 3)
        }
      },
      test("concurrent duplicate subscriptions share one pending acquisition") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            acquired <- Ref.make(0)
            released <- Ref.make(0)
            primary  <- hub
              .subscribe("session", uri, lease(acquired, released) *> entered.succeed(()) *> continue.await)
              .forkScoped
            _         <- entered.await
            duplicate <- hub.subscribe("session", uri, lease(acquired, released)).forkScoped
            _         <- continue.succeed(())
            _         <- primary.join *> duplicate.join
            _         <- hub.close("session")
            count     <- acquired.get
            freed     <- released.get
          yield assertTrue(count == 1, freed == 1)
        }
      },
      test("failed, interrupted, and defective acquisitions close their scopes and permit retry") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            acquired <- Ref.make(0)
            released <- Ref.make(0)
            _        <- open(hub)
            failed   <- hub
              .subscribe(
                "session",
                uri,
                lease(acquired, released) *> ZIO.fail(ResourceAccessError.Unavailable("offline")),
              )
              .either
            interrupted <- hub.subscribe("session", uri, lease(acquired, released) *> ZIO.interrupt).exit
            defective   <- hub
              .subscribe("session", uri, lease(acquired, released) *> ZIO.dieMessage("acquisition defect"))
              .exit
            _     <- hub.subscribe("session", uri, lease(acquired, released))
            _     <- hub.close("session")
            count <- acquired.get
            freed <- released.get
          yield assertTrue(
            failed == Left(ResourceAccessError.Unavailable("offline")),
            interrupted.isInterrupted,
            defective.isFailure,
            count == 4,
            freed == 4,
          )
        }
      },
      test("last detach cancels pending acquisition with its gate unresolved and permits a fresh lease") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            listener <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
            _        <- hub.attach("session").provideEnvironment(ZEnvironment[Scope](listener))
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            stopped  <- Promise.make[Nothing, Unit]
            released <- Ref.make(0)
            pending  <- hub
              .subscribe(
                "session",
                uri,
                (ZIO.acquireRelease(ZIO.unit)(_ => released.update(_ + 1)) *>
                  entered.succeed(()) *> continue.await).onInterrupt(stopped.succeed(()).unit),
              )
              .forkScoped
            _          <- entered.await
            _          <- listener.close(Exit.unit)
            outcome    <- pending.await
            _          <- stopped.await
            unresolved <- continue.poll
            early      <- released.get
            queue      <- hub.attach("session")
            _          <- hub.publish(updated, Some(uri))
            stale      <- queue.poll
            _          <- hub.subscribe("session", uri, ZIO.acquireRelease(ZIO.unit)(_ => released.update(_ + 1)))
            _          <- hub.publish(updated, Some(uri))
            fresh      <- queue.poll
            _          <- hub.close("session")
            finalCount <- released.get
          yield assertTrue(
            early == 1,
            outcome.causeOption
              .flatMap(_.failureOption)
              .contains(ResourceAccessError.Unavailable("subscription lifetime ended")),
            unresolved.isEmpty,
            stale.isEmpty,
            fresh.contains(updated),
            finalCount == 2,
          )
        }
      },
      test("unsubscribe cancels pending acquisition with its gate unresolved and releases once") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            queue    <- hub.attach("session")
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            stopped  <- Promise.make[Nothing, Unit]
            released <- Ref.make(0)
            pending  <- hub
              .subscribe(
                "session",
                uri,
                (ZIO.acquireRelease(ZIO.unit)(_ => released.update(_ + 1)) *>
                  entered.succeed(()) *> continue.await).onInterrupt(stopped.succeed(()).unit),
              )
              .forkScoped
            _          <- entered.await
            _          <- hub.unsubscribe("session", uri)
            outcome    <- pending.await
            _          <- stopped.await
            unresolved <- continue.poll
            _          <- hub.publish(updated, Some(uri))
            stale      <- queue.poll
            _          <- hub.unsubscribe("session", uri)
            _          <- hub.close("session")
            count      <- released.get
          yield assertTrue(outcome.isFailure, unresolved.isEmpty, stale.isEmpty, count == 1)
        }
      },
      test("session close cancels pending acquisition with its gate unresolved and releases once") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            queue    <- hub.attach("session")
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            stopped  <- Promise.make[Nothing, Unit]
            released <- Ref.make(0)
            pending  <- hub
              .subscribe(
                "session",
                uri,
                (ZIO.acquireRelease(ZIO.unit)(_ => released.update(_ + 1)) *>
                  entered.succeed(()) *> continue.await).onInterrupt(stopped.succeed(()).unit),
              )
              .forkScoped
            _          <- entered.await
            _          <- hub.close("session")
            outcome    <- pending.await
            _          <- stopped.await
            unresolved <- continue.poll
            _          <- hub.close("session")
            count      <- released.get
            shut       <- queue.isShutdown
            retained   <- hub.contains("session")
          yield assertTrue(outcome.isFailure, unresolved.isEmpty, count == 1, shut, !retained)
        }
      },
      test("retirement cancels pending acquisition and rejects new subscriptions while retaining session identity") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            stopped  <- Promise.make[Nothing, Unit]
            released <- Ref.make(0)
            pending  <- hub
              .subscribe(
                "session",
                uri,
                (ZIO.acquireRelease(ZIO.unit)(_ => released.update(_ + 1)) *>
                  entered.succeed(()) *> continue.await).onInterrupt(stopped.succeed(()).unit),
              )
              .forkScoped
            _          <- entered.await
            _          <- hub.retire("session")
            outcome    <- pending.await
            _          <- stopped.await
            unresolved <- continue.poll
            rejected   <- hub.subscribe("session", uri).either
            retained   <- hub.contains("session")
            _          <- hub.retire("session")
            count      <- released.get
          yield assertTrue(outcome.isFailure, unresolved.isEmpty, rejected.isLeft, retained, count == 1)
        }
      },
      test(
        "uninterruptible acquisition remains supervised and closes its late finalizer without restoring membership"
      ) {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            listener <- ZIO.acquireRelease(Scope.make)(_.close(Exit.unit))
            _        <- hub.attach("session").provideEnvironment(ZEnvironment[Scope](listener))
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            finished <- Promise.make[Nothing, Unit]
            released <- Ref.make(0)
            pending  <- hub
              .subscribe(
                "session",
                uri,
                ZIO.uninterruptible {
                  (entered.succeed(()) *> continue.await *>
                    ZIO.acquireRelease(ZIO.unit)(_ => released.update(_ + 1))).ensuring(finished.succeed(()))
                },
              )
              .forkScoped
            _          <- entered.await
            _          <- ZIO.addFinalizer(continue.succeed(()) *> finished.await)
            _          <- listener.close(Exit.unit)
            _          <- TestClock.adjust(Duration.Zero)
            waiting    <- pending.poll
            unresolved <- continue.poll
            before     <- released.get
            queue      <- hub.attach("session")
            _          <- continue.succeed(())
            outcome    <- pending.await
            _          <- finished.await
            _          <- hub.publish(updated, Some(uri))
            stale      <- queue.poll
            count      <- released.get
          yield assertTrue(
            waiting.isEmpty,
            outcome.isFailure,
            unresolved.isEmpty,
            before == 0,
            count == 1,
            stale.isEmpty,
          )
        }
      },
      test("unsubscribe waits for an admitted enqueue and forbids new enqueues after completion") {
        ZIO.scoped {
          for
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            session  <- ZIO.acquireRelease(
              ResourceSession.make(None, entered.succeed(()) *> continue.await)
            )(_.shutdown)
            queue      <- session.listen
            _          <- session.subscribe(uri, ZIO.unit)
            publishing <- session.offer(updated, Some(uri)).forkScoped
            _          <- entered.await
            closing    <- session.unsubscribe(uri).forkScoped
            _          <- ZIO.addFinalizer(continue.succeed(()).unit)
            _          <- TestClock.adjust(Duration.Zero)
            blocked    <- closing.poll
            _          <- continue.succeed(())
            _          <- publishing.join *> closing.join
            admitted   <- queue.poll
            _          <- session.offer(updated, Some(uri))
            stale      <- queue.poll
          yield assertTrue(blocked.isEmpty, admitted.contains(updated), stale.isEmpty)
        }
      },
      test("unsubscribe invalidates membership before running user finalizers outside the publication gate") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            queue    <- hub.attach("session")
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            _        <- hub.subscribe(
              "session",
              uri,
              ZIO.acquireRelease(ZIO.unit)(_ => entered.succeed(()) *> continue.await),
            )
            closing <- hub.unsubscribe("session", uri).forkScoped
            _       <- ZIO.addFinalizer(continue.succeed(()).unit)
            _       <- entered.await
            _       <- hub.publish(updated, Some(uri))
            during  <- queue.poll
            _       <- continue.succeed(())
            _       <- closing.join
            _       <- hub.publish(updated, Some(uri))
            after   <- queue.poll
          yield assertTrue(during.isEmpty, after.isEmpty)
        }
      },
      test("a shut listener queue cannot interrupt publication to remaining listeners or sessions") {
        ZIO.scoped {
          for
            hub       <- ZIO.succeed(new SessionHub)
            _         <- open(hub)
            _         <- ZIO.acquireRelease(hub.open("other"))(_ => hub.close("other"))
            shut      <- hub.attach("session")
            remaining <- hub.attach("session")
            other     <- hub.attach("other")
            _         <- hub.subscribe("session", uri)
            _         <- hub.subscribe("other", uri)
            _         <- shut.shutdown
            _         <- hub.publish(updated, Some(uri))
            first     <- remaining.poll
            second    <- other.poll
          yield assertTrue(first.contains(updated), second.contains(updated))
        }
      },
      test("interrupting close cannot strand queues or leases after removing session identity") {
        ZIO.scoped {
          for
            hub      <- ZIO.succeed(new SessionHub)
            _        <- open(hub)
            queue    <- hub.attach("session")
            entered  <- Promise.make[Nothing, Unit]
            continue <- Promise.make[Nothing, Unit]
            released <- Ref.make(0)
            _        <- hub.subscribe(
              "session",
              uri,
              ZIO.acquireRelease(ZIO.unit)(_ => entered.succeed(()) *> continue.await *> released.update(_ + 1)),
            )
            closing  <- hub.close("session").forkScoped
            _        <- ZIO.addFinalizer(continue.succeed(()).unit)
            _        <- entered.await
            _        <- closing.interruptFork
            retained <- hub.contains("session")
            _        <- continue.succeed(())
            _        <- closing.await
            shut     <- queue.isShutdown
            count    <- released.get
          yield assertTrue(!retained, shut, count == 1)
        }
      },
    )
    tests @@ TestAspect.timeout(10.seconds)
end ResourceSessionSpec
