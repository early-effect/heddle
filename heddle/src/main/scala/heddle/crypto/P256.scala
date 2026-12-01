package heddle.crypto

import heddle.error.HeddleError
import zio.{Chunk, IO, ULayer, ZIO}

/** Uncompressed P-256 public point, X and Y each 32 bytes, big-endian. */
final case class P256Public private (x: Chunk[Byte], y: Chunk[Byte])

object P256Public:
  def from(x: Chunk[Byte], y: Chunk[Byte]): Either[P256Error, P256Public] =
    if x.length != 32 then Left(P256Error.InvalidKey("x"))
    else if y.length != 32 then Left(P256Error.InvalidKey("y"))
    else Right(new P256Public(x, y))

enum P256Error(val message: String) extends HeddleError:
  /** This platform has no P-256 implementation yet. */
  case Unavailable(reason: String) extends P256Error(reason)
  case InvalidKey(reason: String)  extends P256Error(s"P-256 key: $reason")
  case Failed(reason: String)      extends P256Error(s"P-256 verification failed: $reason")

/** ES256 (ECDSA P-256 with SHA-256). `sig` is the COSE raw form, `r || s`, 32 bytes each.
  *
  * Verification is JVM today. JS and Native fail with [[P256Error.Unavailable]] until they supply a platform body.
  */
trait P256:
  def verifySha256(pub: P256Public, payload: Chunk[Byte], sig: Chunk[Byte]): IO[P256Error, Boolean]

object P256:
  def verifySha256(pub: P256Public, payload: Chunk[Byte], sig: Chunk[Byte]): ZIO[P256, P256Error, Boolean] =
    ZIO.serviceWithZIO(_.verifySha256(pub, payload, sig))

  def live: ULayer[P256] = P256Platform.live
end P256
