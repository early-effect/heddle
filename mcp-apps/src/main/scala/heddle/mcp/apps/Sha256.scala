package heddle.mcp.apps

import heddle.mcp.protocol.Sha256 as Digest
import zio.Chunk

/** SHA-256 (FIPS 180-4). The algorithm lives in [[heddle.mcp.protocol.Sha256]] so a server can hash without this
  * module. `Sha256Spec` checks the FIPS vectors and `Sha256OracleSpec`, on the JVM, checks `MessageDigest`.
  */
object Sha256:
  def digest(bytes: Chunk[Byte]): Chunk[Byte] = Digest.digest(bytes)
  def hex(bytes: Chunk[Byte]): String         = Digest.hex(bytes)
