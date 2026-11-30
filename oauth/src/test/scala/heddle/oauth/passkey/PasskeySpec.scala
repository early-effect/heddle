package heddle.oauth.passkey

import heddle.*
import heddle.crypto.{Digest, P256}
import heddle.mcp.Mcp
import heddle.mcp.approval.{ChallengeStore, StepUp, WebAuthnFault, WebAuthnVerifier}
import heddle.mcp.protocol.{CallToolResult, ClientRequest, Message, RequestId, ToolName}
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.{Assertion as _, *}

final case class PasskeyNote(path: String) derives Schema, JsonCodec

/** CBOR, COSE, authenticator data, and the checks that happen before a signature. */
object PasskeySpec extends ZIOSpecDefault:
  private val origin = "https://example.com"
  private val rpId   = "example.com"
  private val policy = PasskeyPolicy(rpId, Set(origin), UserVerification.Preferred)
  private val strict = PasskeyPolicy(rpId, Set(origin), UserVerification.Required)
  private val tool   = ToolName("add_note")

  def spec = suite("Passkeys")(
    test("definite integers round-trip") {
      check(Gen.long(0L, 65535L), Gen.long(-65535L, -1L)) { (u, n) =>
        val unsigned = Cbor.decode(PasskeyFixture.uint(u))
        val negative = Cbor.decode(PasskeyFixture.nint(n))
        assertTrue(unsigned == Right(Cbor.Value.UInt(u)), negative == Right(Cbor.Value.NInt(n)))
      }
    },
    test("a COSE key is EC2 P-256, public, and ES256 when alg is present") {
      val ok    = CoseKey.p256(PasskeyFixture.cose)
      val noAlg = CoseKey.p256(PasskeyFixture.coseWithoutAlg)
      val alg   = CoseKey.p256(PasskeyFixture.withAlg(-8))
      val kty   = CoseKey.p256(PasskeyFixture.withKty(1))
      val crv   = CoseKey.p256(PasskeyFixture.withCrv(2))
      val priv  = CoseKey.p256(PasskeyFixture.withPrivate)
      assertTrue(
        ok.isRight,
        noAlg.isRight,
        alg == Left(CoseError.UnsupportedAlg(-8)),
        kty == Left(CoseError.UnsupportedKty(1)),
        crv == Left(CoseError.UnsupportedCrv(2)),
        priv == Left(CoseError.NotPublic),
      )
    },
    test("CBOR refuses indefinite lengths, tags, duplicates, overflow, and a nest") {
      val wide = Cbor.decode(PasskeyFixture.map(17))
      val fit  = Cbor.decode(PasskeyFixture.map(16))
      assertTrue(
        Cbor.decode(Chunk(0x5f.toByte, 0xff.toByte)) == Left(Cbor.Error.Indefinite),
        Cbor.decode(Chunk(0xc0.toByte, 0x00.toByte)) == Left(Cbor.Error.Unsupported),
        Cbor.decode(Chunk(0xa2.toByte, 0x01.toByte, 0x01.toByte, 0x01.toByte, 0x02.toByte)) ==
          Left(Cbor.Error.DuplicateKey),
        Cbor.decode(Chunk(0x1b.toByte) ++ Chunk.fill(8)(0xff.toByte)) == Left(Cbor.Error.Overflow),
        Cbor.decode(PasskeyFixture.nest(20)) == Left(Cbor.Error.TooLarge),
        Cbor.decode(Chunk(0x61.toByte, 0xff.toByte)) == Left(Cbor.Error.BadUtf8),
        Cbor.decode(Chunk(0x01.toByte, 0x02.toByte)) == Left(Cbor.Error.Trailing),
        wide == Left(Cbor.Error.TooLarge),
        fit.isRight,
      )
    },
    test("base64url round-trips and rejects a short quantum") {
      check(Gen.int(0, 64).flatMap(n => Gen.listOfN(n)(Gen.byte).map(Chunk.fromIterable))) { bytes =>
        assertTrue(B64.decode(B64.encode(bytes)) == Right(bytes))
      }.map(_ && assertTrue(B64.decode("A").isLeft))
    },
    test("UP is bit 0, UV is bit 2, and the counter is big-endian") {
      check(Gen.byte, Gen.int(0, 255), Gen.int(0, 255), Gen.int(0, 255), Gen.int(0, 255)) { (flag, a, b, c, d) =>
        val bytes  = Chunk.fill(32)(0.toByte) ++ Chunk(flag, a.toByte, b.toByte, c.toByte, d.toByte)
        val expect =
          ((a.toLong & 0xff) << 24) | ((b.toLong & 0xff) << 16) | ((c.toLong & 0xff) << 8) | (d.toLong & 0xff)
        Assertion.authenticator(bytes) match
          case Right(data) =>
            assertTrue(
              data.userPresent == ((flag & 0x01) != 0),
              data.userVerified == ((flag & 0x04) != 0),
              data.signCount == expect,
            )
          case Left(_) => assertTrue(false)
      }
    },
    test("a short authenticatorData and a clientDataJSON of the wrong ceremony are refused") {
      val short = Assertion.authenticator(Chunk.fill(36)(0.toByte))
      val made  = Assertion.client(PasskeyFixture.client("abc", origin, "webauthn.create"))
      assertTrue(short == Left(AssertionError.AuthenticatorData), made.map(_.kind) == Right("webauthn.create"))
    },
    test("a sign count moves forward, and two zeros stay") {
      check(Gen.long(0L, 500L), Gen.long(0L, 500L)) { (first, second) =>
        val id = Chunk[Byte](1)
        (for
          store <- ZIO.service[PasskeyStore]
          _     <- store.register(id, PasskeyFixture.cose, None)
          _     <- store.witness(id, first)
          again <- store.witness(id, second).either
          got   <- store.get(id)
        yield
          val moved = !PasskeyStore.regresses(first, second)
          assertTrue(again.isRight == moved, got.map(_.signCount).contains(if moved then second else first))
        ).provide(PasskeyStore.memory)
      }
    },
    test("register refuses an empty id, a duplicate, a private key, and a full store") {
      val id = Chunk[Byte](1)
      (for
        store <- ZIO.service[PasskeyStore]
        empty <- store.register(Chunk.empty, PasskeyFixture.cose, None).either
        _     <- store.register(id, PasskeyFixture.cose, None)
        again <- store.register(id, PasskeyFixture.cose, None).either
        priv  <- store.register(Chunk[Byte](2), PasskeyFixture.withPrivate, None).either
        third <- store.register(Chunk[Byte](3), PasskeyFixture.cose, None).either
      yield assertTrue(
        empty == Left(PasskeyStoreError.EmptyId),
        again == Left(PasskeyStoreError.Duplicate),
        priv == Left(PasskeyStoreError.Key(CoseError.NotPublic)),
        third == Left(PasskeyStoreError.Capacity(1)),
      )).provide(PasskeyStore.memory(1))
    },
    test("a snapshot keeps the credential and refuses a duplicate id or a new version") {
      val id = Chunk[Byte](1)
      CoseKey.p256(PasskeyFixture.cose) match
        case Left(_)    => assertTrue(false)
        case Right(pub) =>
          val row     = Passkey(id, PasskeyFixture.cose, pub, 4L, Some(Chunk[Byte](9)))
          val decoded = PasskeyStore.decode(PasskeyStore.encode(Vector(row, row)))
          val once    = PasskeyStore.decode(PasskeyStore.encode(Vector(row)))
          assertTrue(
            PasskeyStore.decode("") == Right(Vector.empty),
            PasskeyStore.decode("""{"version":2,"credentials":[]}""") ==
              Left(PasskeyStoreError.UnsupportedVersion(2)),
            decoded == Left(PasskeyStoreError.Undecodable),
            once.map(_.map(p => (p.id, p.signCount, p.userHandle))) ==
              Right(Vector((id, 4L, Some(Chunk[Byte](9))))),
          )
    },
    test("the wrong origin, challenge, rpId, user handle, or missing UP fails before the signature") {
      val id = Chunk[Byte](1)
      for
        store   <- ZIO.service[PasskeyStore]
        _       <- store.register(id, PasskeyFixture.cose, Some(Chunk[Byte](1.toByte, 2.toByte)))
        check   <- ZIO.service[WebAuthnVerifier]
        origin  <- check.verify("abc", PasskeyFixture.assertion(id, "abc", 0x05, "https://evil.example", None)).either
        stale   <- check.verify("abc", PasskeyFixture.assertion(id, "other", 0x05, originHost, None)).either
        up      <- check.verify("abc", PasskeyFixture.assertion(id, "abc", 0x00, originHost, None)).either
        unknown <- check.verify("abc", PasskeyFixture.assertion(Chunk[Byte](9), "abc", 0x05, originHost, None)).either
        handle  <- check
          .verify("abc", PasskeyFixture.assertion(id, "abc", 0x05, originHost, Some(Chunk[Byte](9))))
          .either
        omit <- check.verify("abc", PasskeyFixture.assertion(id, "abc", 0x05, originHost, None)).either
        kind <- check
          .verify("abc", PasskeyFixture.assertion(id, "abc", 0x05, originHost, None, "webauthn.create"))
          .either
      yield assertTrue(
        origin == Left(WebAuthnFault.Origin),
        stale == Left(WebAuthnFault.Challenge),
        up == Left(WebAuthnFault.UserPresent),
        unknown == Left(WebAuthnFault.UnknownCredential),
        handle == Left(WebAuthnFault.Invalid),
        omit == Left(WebAuthnFault.RpId),
        kind == Left(WebAuthnFault.Invalid),
      )
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("UV is required only when the policy says so") {
      val id = Chunk[Byte](1)
      for
        _     <- ZIO.serviceWithZIO[PasskeyStore](_.register(id, PasskeyFixture.cose, None))
        check <- ZIO.service[WebAuthnVerifier]
        uv    <- check.verify("abc", PasskeyFixture.assertion(id, "abc", 0x01, origin, None)).either
      yield assertTrue(uv == Left(WebAuthnFault.UserVerified))
    }.provide(PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(strict)),
    test("a refused assertion spends the challenge") {
      for
        seen <- Ref.make(0)
        mcp  <- ZIO.fromEither(server(seen)).mapError(_.map(_.message).mkString(","))
        args = Json.Obj("path" -> Json.Str("/repo"))
        first <- answered(mcp, args)
        id    <- ZIO.fromOption(field(first, "challenge").collect { case Json.Str(v) => v }).orElseFail("no challenge")
        bad   <- answered(mcp, args, meta(id, PasskeyFixture.assertion(Chunk[Byte](1), id, 0x00, origin, None)))
        again <- answered(mcp, args, meta(id, PasskeyFixture.assertion(Chunk[Byte](1), id, 0x00, origin, None)))
        n     <- seen.get
      yield assertTrue(code(bad).contains(StepUp.UserPresent), code(again).contains(StepUp.Replay), n == 0)
    }.provide(ChallengeStore.memory, PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("a challenge older than a minute is expired") {
      for
        seen <- Ref.make(0)
        mcp  <- ZIO.fromEither(server(seen)).mapError(_.map(_.message).mkString(","))
        args = Json.Obj("path" -> Json.Str("/repo"))
        first <- answered(mcp, args)
        id    <- ZIO.fromOption(field(first, "challenge").collect { case Json.Str(v) => v }).orElseFail("no challenge")
        _     <- TestClock.adjust(61.seconds)
        late  <- answered(mcp, args, meta(id, PasskeyFixture.assertion(Chunk[Byte](1), id, 0x05, origin, None)))
      yield assertTrue(code(late).contains(StepUp.Expired))
    }.provide(ChallengeStore.memory, PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
    test("clientDataJSON has to carry the challenge step-up just spent") {
      for
        seen <- Ref.make(0)
        mcp  <- ZIO.fromEither(server(seen)).mapError(_.map(_.message).mkString(","))
        args = Json.Obj("path" -> Json.Str("/repo"))
        first <- answered(mcp, args)
        id    <- ZIO.fromOption(field(first, "challenge").collect { case Json.Str(v) => v }).orElseFail("no challenge")
        bad   <- answered(mcp, args, meta(id, PasskeyFixture.assertion(Chunk[Byte](1), "other", 0x05, origin, None)))
        n     <- seen.get
      yield assertTrue(code(bad).contains(StepUp.Challenge), n == 0)
    }.provide(ChallengeStore.memory, PasskeyStore.memory, P256.live, Digest.live, Passkeys.verifier(policy)),
  )

  private val originHost = origin

  private def server(seen: Ref[Int]) =
    val write = Endpoint.post("notes").in[PasskeyNote].out[PasskeyNote].mcp("add_note")
    val api   = Api("Shop", "1").bind(write) { _ => seen.update(_ + 1).as(PasskeyNote("/repo")) }
    Mcp.from(api).flatMap(_.requireStepUp(tool))

  private def meta(challenge: String, assertion: Json): Json.Obj =
    Json.Obj(StepUp.MetaKey -> Json.Obj("challenge" -> Json.Str(challenge), "assertion" -> assertion))

  private def code(result: CallToolResult): Option[String] =
    result.structuredContent.flatMap(_.get("error")).collect { case Json.Str(value) => value }

  private def field(result: CallToolResult, name: String): Option[Json] =
    result.structuredContent.flatMap(_.get(name))

  private def answered(
      mcp: Mcp[StepUp.Env],
      args: Json.Obj,
      meta: Json.Obj = Json.Obj(),
  ): ZIO[StepUp.Env, String, CallToolResult] =
    mcp.handle(Message.stateless(RequestId.Num(1), ClientRequest.CallTool(tool, args, meta)).json).flatMap {
      case Some(body: Json.Obj) =>
        body.get("result") match
          case Some(obj: Json.Obj) =>
            obj.toJson.fromJson[CallToolResult] match
              case Right(result) => ZIO.succeed(result)
              case Left(err)     => ZIO.fail(err)
          case other => ZIO.fail(other.fold("missing result")(_.toJson))
      case other => ZIO.fail(other.fold("no answer")(_.toJson))
    }
end PasskeySpec

private[passkey] object PasskeyFixture:
  val x: Chunk[Byte]    = Chunk.fill(32)(2.toByte)
  val y: Chunk[Byte]    = Chunk.fill(32)(3.toByte)
  val cose: Chunk[Byte] = key(0x02.toByte, Some(-7), x, y, privateKey = false)

  val coseWithoutAlg: Chunk[Byte] = key(0x02.toByte, None, x, y, privateKey = false)
  val withPrivate: Chunk[Byte]    = key(0x02.toByte, Some(-7), x, y, privateKey = true)

  def withAlg(alg: Long): Chunk[Byte] = key(0x02.toByte, Some(alg), x, y, privateKey = false)
  def withKty(kty: Long): Chunk[Byte] = key(kty.toByte, Some(-7), x, y, privateKey = false)
  def withCrv(crv: Int): Chunk[Byte]  = key(0x02.toByte, Some(-7), x, y, privateKey = false, crv = crv)

  def client(challenge: String, origin: String, kind: String = "webauthn.get"): Chunk[Byte] =
    val encoded = B64.encode(B64.utf8(challenge))
    B64.utf8(s"""{"type":"$kind","challenge":"$encoded","origin":"$origin"}""")

  def assertion(
      id: Chunk[Byte],
      challenge: String,
      flags: Int,
      origin: String,
      handle: Option[Chunk[Byte]],
      kind: String = "webauthn.get",
  ): Json =
    val auth   = Chunk.fill(32)(0.toByte) ++ Chunk(flags.toByte) ++ Chunk.fill(4)(0.toByte)
    val client = this.client(challenge, origin, kind)
    val fields = Chunk(
      "credentialId"      -> Json.Str(B64.encode(id)),
      "authenticatorData" -> Json.Str(B64.encode(auth)),
      "clientDataJSON"    -> Json.Str(B64.encode(client)),
      "signature"         -> Json.Str(B64.encode(Chunk.fill(64)(0.toByte))),
    )
    Json.Obj(handle.fold(fields)(h => fields :+ ("userHandle" -> Json.Str(B64.encode(h)))))

  def uint(n: Long): Chunk[Byte] =
    if n < 24 then Chunk(n.toByte)
    else if n < 256 then Chunk(24.toByte, n.toByte)
    else Chunk(25.toByte, (n >>> 8).toByte, (n & 0xff).toByte)

  def nint(v: Long): Chunk[Byte] =
    val body = uint(-1L - v)
    body.lift(0) match
      case Some(head) => Chunk(((head & 0xff) | 0x20).toByte) ++ body.drop(1)
      case None       => Chunk.empty

  def nest(n: Int): Chunk[Byte] =
    if n == 0 then Chunk(0x00.toByte) else Chunk(0x81.toByte) ++ nest(n - 1)

  def map(pairs: Int): Chunk[Byte] =
    val header =
      if pairs < 24 then Chunk((0xa0 | pairs).toByte)
      else Chunk(0xb8.toByte, pairs.toByte)
    header ++ Chunk.fromIterable((0 until pairs).flatMap(i => List(i.toByte, 0.toByte)))

  private def key(
      kty: Byte,
      alg: Option[Long],
      x: Chunk[Byte],
      y: Chunk[Byte],
      privateKey: Boolean,
      crv: Int = 1,
  ): Chunk[Byte] =
    val algBytes = alg.fold(Chunk.empty[Byte])(n => Chunk(0x03.toByte) ++ nint(n))
    val scalar   =
      if privateKey then Chunk(0x23.toByte, 0x58.toByte, 32.toByte) ++ Chunk.fill(32)(9.toByte) else Chunk.empty
    val body =
      Chunk(0x01.toByte, kty) ++ algBytes ++ Chunk(0x20.toByte, crv.toByte) ++
        Chunk(0x21.toByte, 0x58.toByte, 32.toByte) ++ x ++
        Chunk(0x22.toByte, 0x58.toByte, 32.toByte) ++ y ++ scalar
    val count  = 4 + alg.size + (if privateKey then 1 else 0)
    val header = if count < 24 then Chunk((0xa0 | count).toByte) else Chunk.empty
    header ++ body
end PasskeyFixture
