package heddle.oauth.passkey

import heddle.crypto.{Digest, P256, P256Error}
import heddle.mcp.approval.{WebAuthnFault, WebAuthnVerifier}
import zio.json.ast.Json
import zio.{Chunk, IO, ZIO, ZLayer}

/** Whether the UV flag is mandatory. `Preferred` accepts an assertion that only sets UP. */
enum UserVerification:
  case Required, Preferred

/** The relying party this process will accept an assertion for. An empty origin set accepts nothing. */
final case class PasskeyPolicy(rpId: String, origins: Set[String], userVerification: UserVerification)

/** ES256 WebAuthn assertion check for [[heddle.mcp.approval.WebAuthnVerifier]]. Absent this layer, step-up stays on
  * [[heddle.mcp.approval.WebAuthnVerifier.notConfigured]].
  *
  * The signed bytes are `authenticatorData || SHA-256(clientDataJSON)`, which is the WebAuthn assertion input.
  * `clientDataJSON.challenge` is the base64url of the UTF-8 bytes of the challenge
  * [[heddle.mcp.approval.ChallengeStore]] minted. This check does not take the challenge: step-up already spent it, and
  * spending it before the signature check is what makes a bad assertion unable to retry.
  */
object Passkeys:
  val Ceremony = "webauthn.get"

  def verifier(policy: PasskeyPolicy): ZLayer[PasskeyStore & P256 & Digest, Nothing, WebAuthnVerifier] =
    ZLayer.fromFunction { (store: PasskeyStore, p256: P256, digest: Digest) =>
      new Check(policy, store, p256, digest)
    }

  private final class Check(policy: PasskeyPolicy, store: PasskeyStore, p256: P256, digest: Digest)
      extends WebAuthnVerifier:
    def verify(challenge: String, assertion: Json): IO[WebAuthnFault, Unit] =
      Assertion.parse(assertion) match
        case Left(_)       => ZIO.fail(WebAuthnFault.Invalid)
        case Right(parsed) =>
          (Assertion.authenticator(parsed.authenticatorData), Assertion.client(parsed.clientDataJson)) match
            case (Right(auth), Right(client)) => check(challenge, parsed, auth, client)
            case _                            => ZIO.fail(WebAuthnFault.Invalid)

    private def check(
        challenge: String,
        parsed: Assertion,
        auth: AuthenticatorData,
        client: ClientData,
    ): IO[WebAuthnFault, Unit] =
      if client.kind != Ceremony then ZIO.fail(WebAuthnFault.Invalid)
      else if !B64.same(client.challenge, B64.utf8(challenge)) then ZIO.fail(WebAuthnFault.Challenge)
      else if !policy.origins.contains(client.origin) then ZIO.fail(WebAuthnFault.Origin)
      else if !auth.userPresent then ZIO.fail(WebAuthnFault.UserPresent)
      else if policy.userVerification == UserVerification.Required && !auth.userVerified then
        ZIO.fail(WebAuthnFault.UserVerified)
      else
        store.get(parsed.credentialId).flatMap {
          case None                                                   => ZIO.fail(WebAuthnFault.UnknownCredential)
          case Some(passkey) if !handleOk(passkey, parsed.userHandle) => ZIO.fail(WebAuthnFault.Invalid)
          case Some(passkey)                                          =>
            digest.sha256(B64.utf8(policy.rpId)).flatMap { rp =>
              if !B64.same(rp, auth.rpIdHash) then ZIO.fail(WebAuthnFault.RpId)
              else
                digest.sha256(parsed.clientDataJson).flatMap { hash =>
                  p256
                    .verifySha256(passkey.publicKey, parsed.authenticatorData ++ hash, parsed.signature)
                    .mapError(crypto)
                    .flatMap {
                      case false => ZIO.fail(WebAuthnFault.BadSignature)
                      case true  =>
                        store.witness(parsed.credentialId, auth.signCount).mapError {
                          case PasskeyStoreError.Counter => WebAuthnFault.Counter
                          case PasskeyStoreError.Unknown => WebAuthnFault.UnknownCredential
                          case PasskeyStoreError.Duplicate | PasskeyStoreError.EmptyId | PasskeyStoreError.Capacity(_) |
                              PasskeyStoreError.Key(_) | PasskeyStoreError.Unreadable(_) |
                              PasskeyStoreError.Undecodable | PasskeyStoreError.Unwritable(_) |
                              PasskeyStoreError.Unavailable | PasskeyStoreError.UnsupportedVersion(_) =>
                            WebAuthnFault.Invalid
                        }
                    }
                }
            }
        }

    private def handleOk(passkey: Passkey, presented: Option[Chunk[Byte]]): Boolean =
      (passkey.userHandle, presented) match
        case (Some(stored), Some(shown)) => B64.same(stored, shown)
        case (_, None)                   => true
        case (None, Some(_))             => false

    private def crypto(error: P256Error): WebAuthnFault =
      error match
        case P256Error.Unavailable(_)                      => WebAuthnFault.NotConfigured
        case P256Error.InvalidKey(_) | P256Error.Failed(_) => WebAuthnFault.Invalid
  end Check
end Passkeys
