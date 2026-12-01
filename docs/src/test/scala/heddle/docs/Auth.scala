package heddle.docs

import heddle.*
import heddle.crypto.{Digest, P256, Rsa}
import heddle.mcp.approval.WebAuthnFault
import heddle.oauth.jose.{Jose, SigningKey, TokenClaims}
import heddle.oauth.passkey.{PasskeyPolicy, PasskeyStore, Passkeys, UserVerification}
import heddle.oauth.rs.JwtVerifier
import specular.*
import specular.ziotest.DocSpecSuite
import zio.*
import zio.json.ast.Json
import zio.test.*

import java.nio.charset.StandardCharsets
import java.util.Base64

object Auth extends DocSpecSuite:

  def doc = page("Auth")(
    md"""
HTTP primitives live in core. JWT verification lives in `heddle-oauth`. Missing credentials from
`Auth.*` are 401 with `WWW-Authenticate`.

On the example hub, writes and MCP HTTP share one bearer. Swagger Authorize and `POST /mcp` are
not two security stories.
""",
    section("Basic, Bearer, API key")(
      md"""
`Middleware.basicAuth` is the lock. `Auth.bearer` is the extractor you `provided` onto routes
that need a subject. API keys are `Auth.apiKey` / `Middleware.apiKey`.
""",
      exampleZIO {
        val locked =
          Routes(Method.GET / "secret" -> Handler.text("ok")) @@ Middleware.basicAuth("ada", "pw")
        val authed =
          Request.get("/secret").copy(headers = Headers.empty.set(Authorization.basic("ada", "pw")))
        for
          denied <- locked(Request.get("/secret"))
          ok     <- locked(authed)
          body   <- ok.body.utf8
        yield (denied.status, ok.status, body)
      }.assert { case (denied, ok, body) =>
        assertTrue(denied == Status.Unauthorized, ok == Status.Ok, body == "ok")
      },
    ),
    section("OAuth / OIDC")(
      md"""
`heddle-oauth` signs and verifies compact JWTs (RS256, our `Jose`), fetches JWKS, and speaks
authorization-code+PKCE, client credentials, refresh, device, and userinfo.

Signing and verifying are effects on the `Rsa` service (`Rsa.live` is the platform's own RSA: the
JCA, Node `crypto`, or OpenSSL). They read `Clock` for `iat` and `exp` and the CSPRNG for `jti`, so a
`TestClock` test can expire a token without waiting. A verifier checks the issuer and requires an
audience; a token whose header names no `kid` verifies only against a one-key set. A remote verifier
fetches its JWKS before its layer is built, refreshes every five minutes, and refetches for an
unknown `kid` at most once every 30 seconds, so forged `kid`s do not become outbound requests.
Failures are typed: `JoseError` inside `OAuthError.InvalidToken`, `RsaError` inside `OAuthError.Crypto`.

Stored passwords are salted PBKDF2-HMAC-SHA256 at 600,000 iterations, checked in constant time.

A loopback OpenID provider is `./histos run oauth --platform jvm --main heddle.oauth.provider.ProviderApp`
(`http://127.0.0.1:8080/.well-known/openid-configuration`).
`./histos run example --platform jvm --main example.Main` embeds that OP next to the box office API
so Swagger Authorize works against the
same process. Seed user `ada` / `ada`. Machine client `machine` / `secret`.
""",
      exampleZIO {
        (for
          key   <- SigningKey.generateRsa("k1")
          token <- Jose.sign(key, TokenClaims("ada", "http://iss", "api", Set("openid"), 5.minutes))
          claim <- JwtVerifier.static(key.publicJwksJson, "http://iss", "api").flatMap(_.verify(token))
        yield (claim.subject, claim.scopes.contains("openid"))).provide(Rsa.live)
      }.assert { case (sub, openid) =>
        assertTrue(sub == "ada", openid)
      },
      md"""
`Endpoint.auth(SecurityScheme.OAuth2(...))` or `HttpBearer` is what Swagger uses for Authorize.
Do not put a second authorization server inside `heddle-mcp`. Resource-server JWT verify is the
adapter MCP HTTP already expects.
""",
    ),
    section("Passkeys")(
      md"""
MCP Apps step-up calls [[heddle.mcp.approval.WebAuthnVerifier]]. Without a verifier,
[[heddle.mcp.approval.WebAuthnVerifier.notConfigured]] refuses every assertion.
`heddle.oauth.passkey.Passkeys.verifier` is the ES256 check: the challenge bytes, an origin on
the allowlist, the UP flag, UV when the policy requires it, the SHA-256 of the relying party id,
and the signature over `authenticatorData || SHA-256(clientDataJSON)`. The signature is COSE
`r || s`. The JVM verifies it with `java.security`. JS and Native refuse with
`WebAuthnFault.NotConfigured` until they grow a P-256 body.

Credentials (id, public COSE key, sign count, user handle) live in [[heddle.oauth.passkey.PasskeyStore]].
`PasskeyStore.memory` is the default. `PasskeyStore.file` is JVM-only. An empty origin set
accepts nothing. A counter may stay at zero. Any other value has to move forward.
""",
      exampleZIO {
        val policy                = PasskeyPolicy("example.com", Set("https://example.com"), UserVerification.Preferred)
        val challenge             = "abc"
        val client                = """{"type":"webauthn.get","challenge":"YWJj","origin":"https://example.com"}"""
        val auth                  = new Array[Byte](37)
        def b64(raw: Array[Byte]) = Base64.getUrlEncoder.withoutPadding.encodeToString(raw)
        val assertion             = Json.Obj(
          "credentialId"      -> Json.Str(b64("cred".getBytes(StandardCharsets.UTF_8))),
          "authenticatorData" -> Json.Str(b64(auth)),
          "clientDataJSON"    -> Json.Str(b64(client.getBytes(StandardCharsets.UTF_8))),
          "signature"         -> Json.Str(b64(new Array[Byte](64))),
        )
        ZIO
          .serviceWithZIO[heddle.mcp.approval.WebAuthnVerifier](_.verify(challenge, assertion).either)
          .provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy))
      }.assert { refused =>
        assertTrue(refused == Left(WebAuthnFault.UserPresent))
      },
    ),
  )
end Auth
