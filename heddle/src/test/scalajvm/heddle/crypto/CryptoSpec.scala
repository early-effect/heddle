package heddle.crypto

import java.math.BigInteger
import java.nio.charset.StandardCharsets
import java.security.interfaces.{ECPrivateKey, ECPublicKey}
import java.security.spec.ECGenParameterSpec
import java.security.{KeyPairGenerator, Signature}
import zio.{Chunk, ZIO}
import zio.durationInt
import zio.test.*

object CryptoSpec extends ZIOSpecDefault:
  def spec =
    suite("Digest and Rsa")(
      test("sha256 empty vector"):
        Digest.sha256(Chunk.empty).map { got =>
          assertTrue(hex(got) == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
        }
      ,
      test("sha256 abc vector"):
        Digest.sha256(utf8("abc")).map { got =>
          assertTrue(hex(got) == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
        }
      ,
      test("RS256 sign and verify"):
        for
          key <- Rsa.generate(2048)
          msg = utf8("rs256-payload")
          sig <- Rsa.signSha256(key, msg)
          ok  <- Rsa.verifySha256(key.public, msg, sig)
          bad <- Rsa.verifySha256(key.public, utf8("other"), sig)
        yield assertTrue(ok, !bad, sig.nonEmpty)
      ,
      test("ES256 verifies raw r||s, including a high-bit r") {
        def once(payload: Chunk[Byte]): ZIO[P256, Throwable | P256Error, (Chunk[Byte], Boolean, Boolean)] =
          sign(payload).flatMap { (pub, raw) =>
            raw.lift(63) match
              case None    => ZIO.fail(new IllegalStateException("sig"))
              case Some(b) =>
                for
                  ok   <- P256.verifySha256(pub, payload, raw)
                  flip <- P256.verifySha256(pub, payload, raw.updated(63, (b ^ 1).toByte))
                yield (raw, ok, flip)
          }
        def high(left: Int): ZIO[P256, Throwable | P256Error, Boolean] =
          once(utf8("es256-payload")).flatMap { (raw, ok, flip) =>
            raw.lift(0) match
              case Some(b) if ok && !flip && (b & 0x80) != 0 => ZIO.succeed(true)
              case _ if left > 1 && ok && !flip              => high(left - 1)
              case _ if left > 1                             => ZIO.fail(new IllegalStateException("verify disagreed"))
              case _                                         => ZIO.fail(new IllegalStateException("no high-bit r"))
          }
        high(48).map(found => assertTrue(found))
      },
      test("a signature that is not 64 bytes is not a signature") {
        P256Public.from(Chunk.fill(32)(1.toByte), Chunk.fill(32)(2.toByte)) match
          case Left(error) => ZIO.fail(error)
          case Right(pub)  =>
            P256.verifySha256(pub, utf8("es256-payload"), Chunk.fill(63)(0.toByte)).map(ok => assertTrue(!ok))
      },
    ).provide(Digest.live, Rsa.live, P256.live) @@ TestAspect.timeout(30.seconds)

  /** JCA signs ASN.1 DER. This parser is not `P256Platform`: it pads each INTEGER back to 32-byte `r || s`. */
  private def sign(payload: Chunk[Byte]): ZIO[Any, Throwable, (P256Public, Chunk[Byte])] =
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
          ZIO
            .attempt {
              val signer = Signature.getInstance("SHA256withECDSA")
              signer.initSign(priv)
              signer.update(payload.toArray)
              (pub, signer.sign())
            }
            .flatMap { (pub, der) =>
              rawRs(der) match
                case None      => ZIO.fail(new IllegalStateException("der"))
                case Some(raw) =>
                  (coord(pub.getW.getAffineX), coord(pub.getW.getAffineY)) match
                    case (Some(x), Some(y)) =>
                      P256Public.from(x, y) match
                        case Right(key) => ZIO.succeed((key, raw))
                        case Left(_)    => ZIO.fail(new IllegalStateException("point"))
                    case _ => ZIO.fail(new IllegalStateException("coord"))
            }
        case _ => ZIO.fail(new IllegalStateException("key"))
      }

  private def coord(n: BigInteger): Option[Chunk[Byte]] =
    val raw = Chunk.fromArray(n.toByteArray)
    val mag = if raw.lift(0).contains(0.toByte) && raw.length > 1 then raw.drop(1) else raw
    if mag.length > 32 then None
    else Some(Chunk.fill(32 - mag.length)(0.toByte) ++ mag)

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

  private def utf8(s: String): Chunk[Byte] =
    Chunk.fromArray(s.getBytes(StandardCharsets.UTF_8))

  private def hex(bytes: Chunk[Byte]): String =
    java.util.HexFormat.of.formatHex(bytes.toArray)
end CryptoSpec
