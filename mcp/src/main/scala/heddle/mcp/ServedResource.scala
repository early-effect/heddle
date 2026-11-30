package heddle.mcp

import heddle.mcp.protocol.{Resource, ResourceContents}
import zio.{Chunk, Scope, ZIO}

/** Internal diagnostic for a request-independent reader failure. It is never sent to clients. */
final case class ResourceUnavailable(reason: String)

/** Metadata is public. Content and subscription admission are closed until `.public` or `.authorize` is supplied.
  *
  * {{{
  * ServedResource.text(Resource("notes://help", "help"), "Help").public
  * }}}
  */
final class ServedResource[-R] private (
    val resource: Resource,
    val read: ResourceRequest => ZIO[R, ResourceAccessError, Chunk[ResourceContents]],
    private val policy: ServedResource.Policy[R],
    private[mcp] val acquire: ResourceRequest => ZIO[R & Scope, ResourceAccessError, Unit],
):
  /** Replaces the policy for each read, subscribe, and unsubscribe. A subscription's grant lasts until release;
    * changing credentials does not revoke an admitted subscription. URI-only broadcasts cannot target this policy.
    */
  def authorize[R1](
      allow: (ResourceRequest, ResourceOperation) => ZIO[R1, ResourceAccessError, Unit]
  ): ServedResource[R & R1] =
    new ServedResource(resource, read, ServedResource.Policy.Custom(allow), acquire)

  /** Explicitly allows every operation and enables URI-only broadcasts to subscribed sessions. */
  def public: ServedResource[R] = new ServedResource(resource, read, ServedResource.Policy.Public, acquire)

  /** Acquires a lease after subscribe authorization. Its scope closes on unsubscribe, session deletion, the last HTTP
    * GET listener disconnecting, or stdio termination. Duplicate subscribe keeps the existing lease.
    */
  def onSubscribe[R1](open: ResourceRequest => ZIO[R1 & Scope, ResourceAccessError, Unit]): ServedResource[R & R1] =
    new ServedResource(resource, read, policy, open)

  private[mcp] def gate(request: ResourceRequest, operation: ResourceOperation): ZIO[R, ResourceAccessError, Unit] =
    policy match
      case ServedResource.Policy.Closed =>
        ZIO.fail(ResourceAccessError.Forbidden("resource access is not configured"))
      case ServedResource.Policy.Public        => ZIO.unit
      case ServedResource.Policy.Custom(allow) => allow(request, operation)

  private[mcp] def publicAccess: Boolean =
    policy match
      case ServedResource.Policy.Closed    => false
      case ServedResource.Policy.Public    => true
      case ServedResource.Policy.Custom(_) => false
end ServedResource

object ServedResource:
  private enum Policy[-R]:
    case Closed extends Policy[Any]
    case Public extends Policy[Any]
    case Custom(allow: (ResourceRequest, ResourceOperation) => ZIO[R, ResourceAccessError, Unit])

  def apply[R](
      resource: Resource,
      read: ResourceRequest => ZIO[R, ResourceAccessError, Chunk[ResourceContents]],
  ): ServedResource[R] =
    new ServedResource(resource, read, Policy.Closed, _ => ZIO.unit)

  /** A request-independent reader. It still needs an explicit access policy. */
  def apply[R](resource: Resource, read: ZIO[R, ResourceUnavailable, Chunk[ResourceContents]]): ServedResource[R] =
    apply(resource, _ => read.mapError(e => ResourceAccessError.Unavailable(e.reason)))

  def text(resource: Resource, body: String): ServedResource[Any] =
    ServedResource(resource, ZIO.succeed(Chunk(ResourceContents.Text(resource.uri, resource.mimeType, body, None))))
end ServedResource
