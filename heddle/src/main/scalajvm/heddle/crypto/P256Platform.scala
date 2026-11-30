package heddle.crypto

import java.math.BigInteger
import java.security.spec.{ECGenParameterSpec, ECParameterSpec, ECPoint, ECPublicKeySpec}
import java.security.{AlgorithmParameters, KeyFactory, Signature, SignatureException}
import zio.{Chunk, IO, ULayer, ZIO, ZLayer}

/** JCA ECDSA. WebAuthn and COSE present `r || s` (RFC 9053). JCA verifies ASN.1 DER, so the raw form is wrapped here.
  */
private[heddle] object P256Platform:
  def live: ULayer[P256] = ZLayer.succeed(Live)

  private object Live extends P256:
    def verifySha256(pub: P256Public, payload: Chunk[Byte], sig: Chunk[Byte]): IO[P256Error, Boolean] =
      der(sig) match
        case None          => ZIO.succeed(false)
        case Some(encoded) =>
          ZIO
            .attempt {
              val point = ECPoint(new BigInteger(1, bytes(pub.x)), new BigInteger(1, bytes(pub.y)))
              val key   = KeyFactory.getInstance("EC").generatePublic(ECPublicKeySpec(point, curve))
              val v     = Signature.getInstance("SHA256withECDSA")
              v.initVerify(key)
              v.update(bytes(payload))
              v
            }
            .mapError(failed)
            .flatMap { v =>
              ZIO.attempt(v.verify(encoded)).catchAll {
                case _: SignatureException => ZIO.succeed(false)
                case other                 => ZIO.fail(failed(other))
              }
            }

  private def failed(cause: Throwable): P256Error = P256Error.Failed(cause.getClass.getName)

  private lazy val curve: ECParameterSpec =
    val params = AlgorithmParameters.getInstance("EC")
    params.init(new ECGenParameterSpec("secp256r1"))
    params.getParameterSpec(classOf[ECParameterSpec])

  /** ASN.1 `SEQUENCE { INTEGER r, INTEGER s }` for a 64-byte raw signature. Anything else is not a signature. */
  private def der(sig: Chunk[Byte]): Option[Array[Byte]] =
    val raw = bytes(sig)
    if raw.length != 64 then None
    else
      val r   = derInt(java.util.Arrays.copyOfRange(raw, 0, 32))
      val s   = derInt(java.util.Arrays.copyOfRange(raw, 32, 64))
      val len = r.length + s.length
      if len > 127 then None
      else Some(Array(0x30.toByte, len.toByte) ++ r ++ s)

  /** `Chunk.toArray` on a slice of an updated chunk writes the update index into the slice. Copy by index instead. */
  private def bytes(chunk: Chunk[Byte]): Array[Byte] =
    val out = new Array[Byte](chunk.length)
    chunk.foldLeft(0) { (i, b) =>
      if i < out.length then out(i) = b
      i + 1
    }
    out

  private def derInt(raw: Array[Byte]): Array[Byte] =
    val mag = new BigInteger(1, raw).toByteArray
    Array(0x02.toByte, mag.length.toByte) ++ mag
end P256Platform
