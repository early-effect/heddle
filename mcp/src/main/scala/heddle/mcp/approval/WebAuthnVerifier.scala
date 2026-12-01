package heddle.mcp.approval

import zio.json.ast.Json
import zio.{IO, ULayer, ZIO, ZLayer}

/** Why an assertion was not accepted. `NotConfigured` means no verifier was provided, or this platform cannot check
  * P-256 yet.
  */
enum WebAuthnFault:
  case NotConfigured
  case Invalid
  case Challenge
  case Origin
  case RpId
  case UserPresent
  case UserVerified
  case UnknownCredential
  case BadSignature
  case Counter

/** Checks one WebAuthn assertion against the challenge the server minted. A verifier that cannot check signatures
  * refuses. It does not accept the call.
  */
trait WebAuthnVerifier:
  def verify(challenge: String, assertion: Json): IO[WebAuthnFault, Unit]

object WebAuthnVerifier:

  /** No verifier was provided, so every assertion is refused. */
  val notConfigured: ULayer[WebAuthnVerifier] =
    ZLayer.succeed(new WebAuthnVerifier:
      def verify(challenge: String, assertion: Json): IO[WebAuthnFault, Unit] =
        ZIO.fail(WebAuthnFault.NotConfigured))
end WebAuthnVerifier
