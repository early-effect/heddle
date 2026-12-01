package heddle.crypto

import scala.annotation.unused
import zio.{Chunk, IO, ULayer, ZIO, ZLayer}

/** Node `crypto` can verify P-256. That body is not written yet, so every check is a typed refusal. */
private[heddle] object P256Platform:
  def live: ULayer[P256] = ZLayer.succeed(Live)

  private object Live extends P256:
    def verifySha256(
        @unused pub: P256Public,
        @unused payload: Chunk[Byte],
        @unused sig: Chunk[Byte],
    ): IO[P256Error, Boolean] =
      ZIO.fail(P256Error.Unavailable("P-256 verification is not implemented for Scala.js"))
end P256Platform
