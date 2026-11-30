package heddle.mcp.apps.host

import heddle.mcp.apps.UiUri
import heddle.mcp.protocol.ToolName
import scala.annotation.unused
import zio.*
import zio.json.*
import zio.json.ast.Json

/** How the one person who can answer replied to a call a view asked to make.
  *
  * [[heddle.mcp.apps.host.ConsentOutcome.AllowOnce]] is this call only.
  * [[heddle.mcp.apps.host.ConsentOutcome.AllowForSession]] lasts for the remembering layer.
  * [[heddle.mcp.apps.host.ConsentOutcome.AllowUntilRevoked]] lasts until [[heddle.mcp.apps.host.ConsentGate.revoke]],
  * and a file [[heddle.mcp.apps.host.GrantStore]] keeps it across a restart.
  */
enum ConsentOutcome derives JsonCodec:
  case AllowOnce, AllowForSession, AllowUntilRevoked, Rejected, Cancelled, Unavailable

  def allows: Boolean = this match
    case AllowOnce | AllowForSession | AllowUntilRevoked => true
    case Rejected | Cancelled | Unavailable              => false

  /** What a remembering gate stores. Allow-once is not stored. */
  def lifetime: Option[GrantLifetime] = this match
    case AllowForSession                                => Some(GrantLifetime.Session)
    case AllowUntilRevoked                              => Some(GrantLifetime.UntilRevoked)
    case AllowOnce | Rejected | Cancelled | Unavailable => None
end ConsentOutcome

/** One call a view asked to make, as the user is shown it. `summary` is the tool's own title or description. A host
  * that did not read one leaves it off the wire, and a missing field is the same as none.
  */
final case class ConsentRequest(
    server: ServerName,
    view: UiUri,
    tool: ToolName,
    arguments: Json.Obj,
    summary: Option[String] = None,
) derives JsonCodec

/** The one gate between a view and a tool call. The iframe is never the answerer, and installing a server is not
  * consent for what its view asks.
  *
  * A remembering gate asks through the host's dialog, then stores an answer that has a
  * [[heddle.mcp.apps.host.GrantLifetime]]. The next call of that server, view, and tool is allowed without asking.
  * [[heddle.mcp.apps.host.ConsentGate.revoke]] forgets it. The in-memory store is the default. Pass a
  * [[heddle.mcp.apps.host.GrantStore]] to keep allow-until-revoked grants somewhere else.
  *
  * {{{
  * ConsentGate.remembering(dialog, GrantStore.file("grants.json"))
  * }}}
  */
trait ConsentGate:
  def decide(request: ConsentRequest): UIO[ConsentOutcome]

  /** Forgets a grant for this server, view, and tool. A gate that stores nothing succeeds and changes nothing. */
  def revoke(
      @unused server: ServerName,
      @unused view: UiUri,
      @unused tool: ToolName,
  ): IO[GrantStoreError, Unit] = ZIO.unit
end ConsentGate

object ConsentGate:
  /** No one can answer, so every call a view asks for is refused. */
  val unavailable: ULayer[ConsentGate] =
    ZLayer.succeed(new ConsentGate:
      def decide(request: ConsentRequest): UIO[ConsentOutcome] = ZIO.succeed(ConsentOutcome.Unavailable))

  /** Asks through `ask`, and remembers in memory for as long as this layer lives. Allow-until-revoked dies with the
    * process. Allow-for-session dies when the layer closes.
    */
  def remembering(ask: ConsentRequest => UIO[ConsentOutcome]): ULayer[ConsentGate] =
    ConsentMemory.layer >>> ZLayer.fromFunction((memory: ConsentMemory) => memory.gate(ask))

  /** Asks through `ask`, and remembers in `store`. A file store keeps allow-until-revoked grants across a restart.
    * Allow-for-session is not reloaded. JS has no file store: that layer fails with
    * [[heddle.mcp.apps.host.GrantStoreError.Unavailable]].
    */
  def remembering(
      ask: ConsentRequest => UIO[ConsentOutcome],
      store: ZLayer[Any, GrantStoreError, GrantStore],
  ): ZLayer[Any, GrantStoreError, ConsentGate] =
    ConsentMemory.layer(store) >>> ZLayer.fromFunction((memory: ConsentMemory) => memory.gate(ask))
end ConsentGate

/** What the user allowed, shared by every gate built from this memory. A host with a dialog per frame gives each frame
  * its own gate, so the frame's own dialog answers it, and shares one memory, so a grant means the same everywhere on
  * the page.
  *
  * The no-argument layer keeps grants in memory. Pass a [[heddle.mcp.apps.host.GrantStore]] to load a snapshot when the
  * layer opens. [[heddle.mcp.apps.host.RemoteFrame]] reads this service and builds its gate from it.
  */
final class ConsentMemory private (store: GrantStore, scope: Scope):
  /** A gate that answers from this memory, and asks through `ask` for anything it does not hold. */
  def gate(ask: ConsentRequest => UIO[ConsentOutcome]): ConsentGate = new ConsentGate:
    def decide(request: ConsentRequest): UIO[ConsentOutcome] =
      val key = GrantKey(request.server, request.view, request.tool)
      store.held(key).orElseSucceed(None).flatMap {
        case Some(life) => ZIO.succeed(ConsentMemory.outcome(life))
        case None       =>
          ask(request).flatMap { outcome =>
            outcome.lifetime match
              case None       => ZIO.succeed(outcome)
              case Some(life) =>
                scope.extend(store.remember(key, life)).ignore.as(outcome)
          }
      }

    override def revoke(server: ServerName, view: UiUri, tool: ToolName): IO[GrantStoreError, Unit] =
      store.revoke(GrantKey(server, view, tool))
end ConsentMemory

object ConsentMemory:
  private def outcome(lifetime: GrantLifetime): ConsentOutcome = lifetime match
    case GrantLifetime.Session      => ConsentOutcome.AllowForSession
    case GrantLifetime.UntilRevoked => ConsentOutcome.AllowUntilRevoked

  /** A memory opened in the caller's scope. Tests use this. Production code provides `layer`. */
  def make: URIO[Scope, ConsentMemory] =
    layer.build.map(_.get[ConsentMemory])

  val layer: ULayer[ConsentMemory] =
    GrantStore.memory >>> fromStore

  def layer(store: ZLayer[Any, GrantStoreError, GrantStore]): ZLayer[Any, GrantStoreError, ConsentMemory] =
    store >>> fromStore

  private def fromStore: ZLayer[GrantStore, Nothing, ConsentMemory] =
    ZLayer.scoped {
      for
        store <- ZIO.service[GrantStore]
        scope <- ZIO.scope
      yield ConsentMemory(store, scope)
    }
end ConsentMemory
