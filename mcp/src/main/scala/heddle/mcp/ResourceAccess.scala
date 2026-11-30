package heddle.mcp

import heddle.http.header.Headers
import scala.quoted.*

/** Stable application identity derived from a verified principal, not a bearer token or a session id.
  *
  * {{{
  * val owner = SessionOwner("tenant:alice")
  * }}}
  */
opaque type SessionOwner = String

object SessionOwner:
  enum Error:
    case Empty, InvalidCharacter

  def from(raw: String): Either[Error, SessionOwner] =
    if raw.isEmpty then Left(Error.Empty)
    else if raw.exists(c => c.isControl || c.isWhitespace) then Left(Error.InvalidCharacter)
    else Right(raw)

  inline def apply(inline raw: String): SessionOwner = ${ literal('raw) }

  extension (owner: SessionOwner) def value: String = owner

  private def literal(raw: Expr[String])(using Quotes): Expr[SessionOwner] =
    raw.value match
      case Some(value) =>
        from(value) match
          case Right(_) => Expr(value)
          case Left(e)  => quotes.reflect.report.errorAndAbort(s"Invalid session owner: $e")
      case None => quotes.reflect.report.errorAndAbort("SessionOwner requires a literal; use SessionOwner.from")
end SessionOwner

/** Current request headers and session identity. A bound session retains its initializing owner. */
final case class ResourceRequest(headers: Headers, sessionId: Option[String], owner: Option[SessionOwner])

enum ResourceOperation:
  case Read, Subscribe, Unsubscribe

/** Reasons are internal diagnostics, never wire messages. Forbidden maps to JSON-RPC -32024 without data; unavailable
  * maps to a sanitized internal error. Owner authentication failures use HTTP 403 or 503 instead.
  */
enum ResourceAccessError:
  case Forbidden(reason: String)
  case Unavailable(reason: String)
