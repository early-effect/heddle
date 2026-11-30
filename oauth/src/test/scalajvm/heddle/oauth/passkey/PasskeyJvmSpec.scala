package heddle.oauth.passkey

import heddle.*
import heddle.crypto.{Digest, P256}
import heddle.mcp.Mcp
import heddle.mcp.approval.{ChallengeStore, StepUp, WebAuthnFault, WebAuthnVerifier}
import heddle.mcp.protocol.{CallToolResult, ClientRequest, Message, RequestId, ToolName}
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.math.BigInteger
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.interfaces.{ECPrivateKey, ECPublicKey}
import java.security.spec.ECGenParameterSpec
import java.security.{KeyPairGenerator, MessageDigest, Signature}
import scala.jdk.CollectionConverters.*

/** WebAuthn signs `authenticatorData || SHA-256(clientDataJSON)`. COSE ES256 is raw `r || s` (RFC 9053), which this
  * suite reads out of a JCA DER signature with its own parser.
  */
object PasskeyJvmSpec extends ZIOSpecDefault:
  private val rpId   = "example.com"
  private val origin = "https://example.com"
  private val policy = PasskeyPolicy(rpId, Set(origin), UserVerification.Required)
  private val tool   = ToolName("add_note")

  def spec = suite("ES256 assertions")(
    test("eight keys and one high-bit r verify") {
      def sample(n: Int): ZIO[PasskeyStore & P256 & Digest & WebAuthnVerifier, Throwable, TestResult] =
        sign(Chunk(n.toByte), s"challenge-$n", 0x05, n.toLong, Chunk.empty, sha256(utf8(rpId))).flatMap { row =>
          accept(row, s"challenge-$n").either.map(got => assertTrue(got == Right(())))
        }
      def high(left: Int): ZIO[PasskeyStore & WebAuthnVerifier, Throwable, TestResult] =
        sign(Chunk(80.toByte), "high-bit", 0x05, 1L, Chunk.empty, sha256(utf8(rpId))).flatMap { row =>
          row.raw.lift(0) match
            case Some(b) if (b & 0x80) != 0 =>
              accept(row, "high-bit").either.map(got => assertTrue(got == Right(())))
            case _ if left > 1 => high(left - 1)
            case _             => ZIO.fail(new IllegalStateException("no high-bit r"))
        }
      ZIO
        .foreach(1 to 8)(sample)
        .flatMap(results => high(48).map(bit => results.foldLeft(assertTrue(true))(_ && _) && bit))
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("bytes after the counter are inside the signed message") {
      val extra = Chunk(0x7e.toByte)
      sign(Chunk(1), "tail", 0x05, 2L, extra, sha256(utf8(rpId))).flatMap { row =>
        for
          _   <- register(row)
          ok  <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("tail", row.assertion)).either
          bad <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("tail", flipLast(row).assertion)).either
        yield assertTrue(ok == Right(()), bad == Left(WebAuthnFault.BadSignature))
      }
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("a flipped signature bit does not move the counter") {
      sign(Chunk(1), "flip", 0x05, 4L, Chunk.empty, sha256(utf8(rpId))).flatMap { row =>
        row.raw.lift(63) match
          case None    => ZIO.fail(new IllegalStateException("sig"))
          case Some(b) =>
            val forged = row.copy(assertion = replaceSig(row, row.raw.updated(63, (b ^ 1).toByte)))
            for
              bad <- accept(forged, "flip").either
              got <- ZIO.serviceWithZIO[PasskeyStore](_.get(row.id))
            yield assertTrue(bad == Left(WebAuthnFault.BadSignature), got.map(_.signCount).contains(0L))
      }
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("a counter that does not advance is refused, and zero may repeat") {
      freshKey.flatMap { key =>
        val hash = sha256(utf8(rpId))
        for
          first  <- signWith(key, Chunk(1), "c1", 0x05, 0L, Chunk.empty, hash)
          _      <- accept(first, "c1")
          second <- signWith(key, Chunk(1), "c2", 0x05, 0L, Chunk.empty, hash)
          zero   <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("c2", second.assertion)).either
          third  <- signWith(key, Chunk(1), "c3", 0x05, 5L, Chunk.empty, hash)
          _      <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("c3", third.assertion))
          back   <- signWith(key, Chunk(1), "c4", 0x05, 5L, Chunk.empty, hash)
          same   <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("c4", back.assertion)).either
          lower  <- signWith(key, Chunk(1), "c5", 0x05, 4L, Chunk.empty, hash)
          down   <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("c5", lower.assertion)).either
          got    <- ZIO.serviceWithZIO[PasskeyStore](_.get(Chunk(1)))
        yield assertTrue(
          zero == Right(()),
          same == Left(WebAuthnFault.Counter),
          down == Left(WebAuthnFault.Counter),
          got.map(_.signCount).contains(5L),
        )
      }
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("a valid signature for the wrong origin, rpId, or a cleared UP flag is still refused") {
      freshKey.flatMap { key =>
        val hash = sha256(utf8(rpId))
        for
          badOrigin <- signWith(key, Chunk(1), "o", 0x05, 1L, Chunk.empty, hash, "https://evil.example")
          origin    <- ZIO.serviceWithZIO[WebAuthnVerifier](_.verify("o", badOrigin.assertion)).either
          badRp     <- signWith(key, Chunk(2), "r", 0x05, 1L, Chunk.empty, Chunk.fill(32)(0.toByte))
          rp        <- accept(badRp, "r").either
          noUp      <- signWith(key, Chunk(3), "u", 0x00, 1L, Chunk.empty, hash)
          up        <- accept(noUp, "u").either
        yield assertTrue(
          origin == Left(WebAuthnFault.Origin),
          rp == Left(WebAuthnFault.RpId),
          up == Left(WebAuthnFault.UserPresent),
        )
      }
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("a credential file reloads the public key and the counter") {
      withFile { path =>
        val id = Chunk[Byte](7)
        for
          _ <- ZIO
            .serviceWithZIO[PasskeyStore](_.register(id, PasskeyFixture.cose, Some(Chunk[Byte](4))))
            .provide(PasskeyStore.file(path))
            .mapError(failed)
          _   <- ZIO.serviceWithZIO[PasskeyStore](_.witness(id, 3L)).provide(PasskeyStore.file(path)).mapError(failed)
          got <- ZIO.serviceWithZIO[PasskeyStore](_.get(id)).provide(PasskeyStore.file(path)).mapError(failed)
        yield assertTrue(
          got.map(_.signCount).contains(3L),
          got.flatMap(_.userHandle).contains(Chunk[Byte](4)),
          got.exists(_.coseKey == PasskeyFixture.cose),
        )
      }
    },
    test("step-up accepts one assertion, then replay and a stale clientData fail") {
      freshKey.flatMap { key =>
        for
          seen <- Ref.make(0)
          mcp  <- ZIO.fromEither(server(seen)).mapError(_.getClass.getName)
          args = Json.Obj("path" -> Json.Str("/repo"))
          first <- answered(mcp, args)
          id    <- ZIO.fromOption(text(first, "challenge")).orElseFail("no challenge")
          row   <- signWith(key, Chunk(1), id, 0x05, 1L, Chunk.empty, sha256(utf8(rpId)))
          _     <- ZIO.serviceWithZIO[PasskeyStore](_.register(row.id, row.cose, None))
          ok    <- answered(mcp, args, meta(id, row.assertion))
          again <- answered(mcp, args, meta(id, row.assertion))
          next  <- answered(mcp, args)
          id2   <- ZIO.fromOption(text(next, "challenge")).orElseFail("no challenge")
          stale <- answered(mcp, args, meta(id2, row.assertion))
          n     <- seen.get
        yield assertTrue(
          !ok.failed,
          code(again).contains(StepUp.Replay),
          code(stale).contains(StepUp.Challenge),
          n == 1,
        )
      }
    }.provide(PasskeyStore.memory, P256.live, Digest.live, ChallengeStore.memory, Passkeys.verifier(policy)),
  ) @@ TestAspect.timeout(60.seconds)

  private def failed(error: PasskeyStoreError): Throwable =
    new IllegalStateException(error.toString)

  private def register(row: Signed): ZIO[PasskeyStore, PasskeyStoreError, Unit] =
    ZIO.serviceWithZIO[PasskeyStore](_.register(row.id, row.cose, None))

  private def accept(
      row: Signed,
      challenge: String,
  ): ZIO[PasskeyStore & WebAuthnVerifier, WebAuthnFault | PasskeyStoreError, Unit] =
    register(row) *> ZIO.serviceWithZIO[WebAuthnVerifier](_.verify(challenge, row.assertion))

  private def server(seen: Ref[Int]) =
    val write = Endpoint.post("notes").in[PasskeyNote].out[PasskeyNote].mcp("add_note")
    val api   = Api("Shop", "1").bind(write) { _ => seen.update(_ + 1).as(PasskeyNote("/repo")) }
    Mcp.from(api).flatMap(_.requireStepUp(tool))

  private def meta(challenge: String, assertion: Json): Json.Obj =
    Json.Obj(StepUp.MetaKey -> Json.Obj("challenge" -> Json.Str(challenge), "assertion" -> assertion))

  private def code(result: CallToolResult): Option[String] =
    result.structuredContent.flatMap(_.get("error")).collect { case Json.Str(value) => value }

  private def text(result: CallToolResult, name: String): Option[String] =
    result.structuredContent.flatMap(_.get(name)).collect { case Json.Str(value) => value }

  private def answered(
      mcp: Mcp[StepUp.Env],
      args: Json.Obj,
      extra: Json.Obj = Json.Obj(),
  ): ZIO[StepUp.Env, String, CallToolResult] =
    mcp.handle(Message.stateless(RequestId.Num(1), ClientRequest.CallTool(tool, args, extra)).json).flatMap {
      case Some(body: Json.Obj) =>
        body.get("result") match
          case Some(obj: Json.Obj) =>
            obj.toJson.fromJson[CallToolResult] match
              case Right(result) => ZIO.succeed(result)
              case Left(err)     => ZIO.fail(err)
          case other => ZIO.fail(other.fold("missing result")(_.toJson))
      case other => ZIO.fail(other.fold("no answer")(_.toJson))
    }

  private def withFile[A](use: String => ZIO[Any, Throwable, A]): ZIO[Any, Throwable, A] =
    ZIO.scoped {
      ZIO
        .acquireRelease(ZIO.attemptBlocking {
          val root = Path.of("target")
          Files.createDirectories(root)
          Files.createTempDirectory(root, "heddle-passkeys")
        })(deleteTree)
        .flatMap(dir => use(dir.resolve("passkeys.json").toString))
    }

  private def deleteTree(path: Path): UIO[Unit] =
    ZIO.attemptBlocking {
      if Files.exists(path) then
        val walk = Files.walk(path)
        try
          walk.iterator.asScala.toList.sortBy(_.getNameCount).reverse.foreach(file => Files.deleteIfExists(file))
        finally walk.close()
    }.ignore

  private final case class Key(cose: Chunk[Byte], priv: ECPrivateKey)
  private final case class Signed(id: Chunk[Byte], cose: Chunk[Byte], assertion: Json, raw: Chunk[Byte])

  private def freshKey: ZIO[Any, Throwable, Key] =
    ZIO
      .attempt {
        val gen = KeyPairGenerator.getInstance("EC")
        gen.initialize(new ECGenParameterSpec("secp256r1"))
        val pair = gen.generateKeyPair()
        val pub  = pair.getPublic match
          case ec: ECPublicKey => Some(ec)
          case _               => None
        val priv = pair.getPrivate match
          case ec: ECPrivateKey => Some(ec)
          case _                => None
        (pub, priv)
      }
      .flatMap {
        case (Some(pub), Some(priv)) =>
          (coord(pub.getW.getAffineX), coord(pub.getW.getAffineY)) match
            case (Some(x), Some(y)) => ZIO.succeed(Key(cose(x, y), priv))
            case _                  => ZIO.fail(new IllegalStateException("coord"))
        case _ => ZIO.fail(new IllegalStateException("key"))
      }

  private def sign(
      id: Chunk[Byte],
      challenge: String,
      flags: Int,
      count: Long,
      extra: Chunk[Byte],
      rpHash: Chunk[Byte],
  ): ZIO[Any, Throwable, Signed] =
    freshKey.flatMap(signWith(_, id, challenge, flags, count, extra, rpHash))

  private def signWith(
      key: Key,
      id: Chunk[Byte],
      challenge: String,
      flags: Int,
      count: Long,
      extra: Chunk[Byte],
      rpHash: Chunk[Byte],
      origin: String = origin,
  ): ZIO[Any, Throwable, Signed] =
    ZIO
      .attempt {
        val auth    = rpHash ++ Chunk(flags.toByte) ++ countBytes(count) ++ extra
        val client  = clientJson(challenge, origin)
        val payload = (auth ++ sha256(client)).toArray
        val signer  = Signature.getInstance("SHA256withECDSA")
        signer.initSign(key.priv)
        signer.update(payload)
        (auth, client, signer.sign())
      }
      .flatMap { (auth, client, der) =>
        rawRs(der) match
          case None      => ZIO.fail(new IllegalStateException("der"))
          case Some(raw) => ZIO.succeed(Signed(id, key.cose, assertion(id, auth, client, raw), raw))
      }

  private def flipLast(row: Signed): Signed =
    val json = row.assertion
    json match
      case obj: Json.Obj =>
        obj.get("authenticatorData") match
          case Some(Json.Str(raw)) =>
            B64.decode(raw) match
              case Right(bytes) if bytes.nonEmpty =>
                val i = bytes.length - 1
                bytes.lift(i) match
                  case Some(b) =>
                    val flipped = bytes.updated(i, (b ^ 1).toByte)
                    val next    = Json.Obj(obj.fields.map { case (k, v) =>
                      if k == "authenticatorData" then k -> Json.Str(b64(flipped)) else k -> v
                    })
                    row.copy(assertion = next)
                  case None => row
              case _ => row
          case _ => row
      case _ => row

  private def replaceSig(row: Signed, raw: Chunk[Byte]): Json =
    row.assertion match
      case obj: Json.Obj =>
        Json.Obj(obj.fields.map { case (k, v) =>
          if k == "signature" then k -> Json.Str(b64(raw)) else k -> v
        })
      case other => other

  private def assertion(id: Chunk[Byte], auth: Chunk[Byte], client: Chunk[Byte], sig: Chunk[Byte]): Json =
    Json.Obj(
      "credentialId"      -> Json.Str(b64(id)),
      "authenticatorData" -> Json.Str(b64(auth)),
      "clientDataJSON"    -> Json.Str(b64(client)),
      "signature"         -> Json.Str(b64(sig)),
    )

  private def clientJson(challenge: String, origin: String): Chunk[Byte] =
    val encoded =
      java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(challenge.getBytes(StandardCharsets.UTF_8))
    utf8(s"""{"type":"webauthn.get","challenge":"$encoded","origin":"$origin"}""")

  private def cose(x: Chunk[Byte], y: Chunk[Byte]): Chunk[Byte] =
    Chunk(0xa5.toByte, 0x01, 0x02, 0x03, 0x26, 0x20, 0x01, 0x21, 0x58, 32.toByte) ++ x ++
      Chunk(0x22, 0x58, 32.toByte) ++ y

  private def countBytes(count: Long): Chunk[Byte] =
    Chunk(
      ((count >>> 24) & 0xff).toByte,
      ((count >>> 16) & 0xff).toByte,
      ((count >>> 8) & 0xff).toByte,
      (count & 0xff).toByte,
    )

  private def sha256(bytes: Chunk[Byte]): Chunk[Byte] =
    Chunk.fromArray(MessageDigest.getInstance("SHA-256").digest(bytes.toArray))

  private def utf8(text: String): Chunk[Byte] =
    Chunk.fromArray(text.getBytes(StandardCharsets.UTF_8))

  private def b64(bytes: Chunk[Byte]): String =
    java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(bytes.toArray)

  private def coord(n: BigInteger): Option[Chunk[Byte]] =
    val raw = Chunk.fromArray(n.toByteArray)
    val mag = if raw.lift(0).contains(0.toByte) && raw.length > 1 then raw.drop(1) else raw
    if mag.length > 32 then None else Some(Chunk.fill(32 - mag.length)(0.toByte) ++ mag)

  private def rawRs(der: Array[Byte]): Option[Chunk[Byte]] =
    if der.length < 2 || (der(0) & 0xff) != 0x30 then None
    else
      val body = der(1) & 0xff
      if body >= 128 || body != der.length - 2 then None
      else
        integer(der, 2).flatMap { (r, at) =>
          integer(der, at).flatMap { (s, end) =>
            if end != der.length then None
            else pad32(r).flatMap(left => pad32(s).map(right => left ++ right))
          }
        }

  private def integer(der: Array[Byte], i: Int): Option[(Chunk[Byte], Int)] =
    if i + 2 > der.length || (der(i) & 0xff) != 0x02 then None
    else
      val n     = der(i + 1) & 0xff
      val start = i + 2
      val end   = start + n
      if n >= 128 || end > der.length then None
      else Some((Chunk.fromArray(der.slice(start, end)), end))

  private def pad32(mag: Chunk[Byte]): Option[Chunk[Byte]] =
    val stripped = mag.dropWhile(_ == 0)
    if stripped.length > 32 then None
    else Some(Chunk.fill(32 - stripped.length)(0.toByte) ++ stripped)
end PasskeyJvmSpec
