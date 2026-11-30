package heddle.oauth.passkey

import heddle.crypto.{P256Error, P256Public}
import zio.Chunk

/** Why a COSE_Key is not an EC2 P-256 public key. */
enum CoseError:
  case Malformed(error: heddle.oauth.passkey.Cbor.Error)
  case NotMap
  case NotPublic
  case UnsupportedKty(kty: Long)
  case UnsupportedCrv(crv: Long)
  case UnsupportedAlg(alg: Long)
  case Missing(field: String)
  case BadCoordinate(field: String)
  case NotBytes(field: String)

/** COSE_Key, EC2, curve P-256, algorithm ES256 when an algorithm is present. Anything else is refused. A private scalar
  * (`d`, label -4) is refused so a key file cannot hold one.
  */
object CoseKey:
  val Kty: Long = 1
  val Alg: Long = 3
  val Crv: Long = -1
  val X: Long   = -2
  val Y: Long   = -3
  val D: Long   = -4

  val KtyEc2: Long   = 2
  val CrvP256: Long  = 1
  val AlgEs256: Long = -7

  def p256(bytes: Chunk[Byte]): Either[CoseError, P256Public] =
    Cbor.decode(bytes).left.map(CoseError.Malformed(_)).flatMap {
      case Cbor.Value.Pairs(pairs) => key(pairs)
      case _                       => Left(CoseError.NotMap)
    }

  private def key(pairs: Chunk[(Cbor.Value, Cbor.Value)]): Either[CoseError, P256Public] =
    if pairs.exists(_._1 == number(D)) then Left(CoseError.NotPublic)
    else
      for
        kty <- required(pairs, Kty)
        _   <- kty match
          case Cbor.Value.UInt(KtyEc2) => Right(())
          case Cbor.Value.UInt(other)  => Left(CoseError.UnsupportedKty(other))
          case Cbor.Value.NInt(other)  => Left(CoseError.UnsupportedKty(other))
          case _                       => Left(CoseError.UnsupportedKty(0))
        _ <- optional(pairs, Alg) match
          case None                            => Right(())
          case Some(Cbor.Value.NInt(AlgEs256)) => Right(())
          case Some(Cbor.Value.UInt(other))    => Left(CoseError.UnsupportedAlg(other))
          case Some(Cbor.Value.NInt(other))    => Left(CoseError.UnsupportedAlg(other))
          case Some(_)                         => Left(CoseError.UnsupportedAlg(0))
        crv <- required(pairs, Crv)
        _   <- crv match
          case Cbor.Value.UInt(CrvP256) => Right(())
          case Cbor.Value.UInt(other)   => Left(CoseError.UnsupportedCrv(other))
          case Cbor.Value.NInt(other)   => Left(CoseError.UnsupportedCrv(other))
          case _                        => Left(CoseError.UnsupportedCrv(0))
        x   <- coord(pairs, X, "x")
        y   <- coord(pairs, Y, "y")
        pub <- P256Public.from(x, y).left.map {
          case P256Error.InvalidKey(field) => CoseError.BadCoordinate(field)
          case _                           => CoseError.BadCoordinate("x")
        }
      yield pub

  private def coord(
      pairs: Chunk[(Cbor.Value, Cbor.Value)],
      label: Long,
      field: String,
  ): Either[CoseError, Chunk[Byte]] =
    required(pairs, label).flatMap {
      case Cbor.Value.Bytes(b) if b.length == 32 => Right(b)
      case Cbor.Value.Bytes(_)                   => Left(CoseError.BadCoordinate(field))
      case _                                     => Left(CoseError.NotBytes(field))
    }

  private def required(pairs: Chunk[(Cbor.Value, Cbor.Value)], label: Long): Either[CoseError, Cbor.Value] =
    optional(pairs, label).toRight(CoseError.Missing(label.toString))

  private def optional(pairs: Chunk[(Cbor.Value, Cbor.Value)], label: Long): Option[Cbor.Value] =
    pairs.collectFirst { case (key, value) if key == number(label) => value }

  private def number(n: Long): Cbor.Value =
    if n >= 0 then Cbor.Value.UInt(n) else Cbor.Value.NInt(n)
end CoseKey
