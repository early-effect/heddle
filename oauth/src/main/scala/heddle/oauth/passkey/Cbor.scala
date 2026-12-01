package heddle.oauth.passkey

import zio.Chunk

import java.nio.charset.{CharacterCodingException, CodingErrorAction, StandardCharsets}

/** The CBOR a COSE_Key needs. One value, definite lengths, depth and width capped so a key cannot be a nest or a flood.
  * Tags, floats, and indefinite lengths are refused.
  */
private[passkey] object Cbor:
  val MaxDepth: Int  = 8
  val MaxItems: Long = 16

  enum Value:
    case UInt(n: Long)
    case NInt(n: Long)
    case Bytes(b: Chunk[Byte])
    case Text(s: String)
    case Items(xs: Chunk[Value])
    case Pairs(xs: Chunk[(Value, Value)])
    case Bool(v: Boolean)
    case Null

  enum Error:
    case Truncated
    case Unsupported
    case Indefinite
    case Overflow
    case Trailing
    case DuplicateKey
    case BadUtf8
    case TooLarge

  def decode(bytes: Chunk[Byte]): Either[Error, Value] =
    read(bytes, 0, 0).flatMap { (value, next) =>
      if next == bytes.length then Right(value) else Left(Error.Trailing)
    }

  private def read(bytes: Chunk[Byte], i: Int, depth: Int): Either[Error, (Value, Int)] =
    if depth > MaxDepth then Left(Error.TooLarge)
    else
      at(bytes, i).flatMap { header =>
        val major = header >>> 5
        val info  = header & 0x1f
        if info == 31 then Left(Error.Indefinite)
        else
          argument(bytes, i + 1, info).flatMap { (n, j) =>
            major match
              case 0 => Right((Value.UInt(n), j))
              case 1 =>
                val neg = if n == Long.MaxValue then Long.MinValue else -1L - n
                Right((Value.NInt(neg), j))
              case 2 => slice(bytes, j, n).map { (chunk, k) => (Value.Bytes(chunk), k) }
              case 3 =>
                slice(bytes, j, n).flatMap { (chunk, k) =>
                  utf8(chunk).map(text => (Value.Text(text), k))
                }
              case 4 =>
                if n > MaxItems then Left(Error.TooLarge)
                else items(bytes, j, n, depth + 1, Chunk.empty)
              case 5 =>
                if n > MaxItems then Left(Error.TooLarge)
                else pairs(bytes, j, n, depth + 1, Chunk.empty)
              case 7 => simple(n, j)
              case _ => Left(Error.Unsupported)
          }
      }

  private def items(
      bytes: Chunk[Byte],
      i: Int,
      left: Long,
      depth: Int,
      acc: Chunk[Value],
  ): Either[Error, (Value, Int)] =
    if left == 0 then Right((Value.Items(acc), i))
    else
      read(bytes, i, depth).flatMap { (value, j) =>
        items(bytes, j, left - 1, depth, acc :+ value)
      }

  private def pairs(
      bytes: Chunk[Byte],
      i: Int,
      left: Long,
      depth: Int,
      acc: Chunk[(Value, Value)],
  ): Either[Error, (Value, Int)] =
    if left == 0 then Right((Value.Pairs(acc), i))
    else
      read(bytes, i, depth).flatMap { (key, j) =>
        if acc.exists(_._1 == key) then Left(Error.DuplicateKey)
        else
          read(bytes, j, depth).flatMap { (value, k) =>
            pairs(bytes, k, left - 1, depth, acc :+ (key, value))
          }
      }

  private def simple(n: Long, j: Int): Either[Error, (Value, Int)] =
    n match
      case 20 => Right((Value.Bool(false), j))
      case 21 => Right((Value.Bool(true), j))
      case 22 => Right((Value.Null, j))
      case _  => Left(Error.Unsupported)

  private def argument(bytes: Chunk[Byte], i: Int, info: Int): Either[Error, (Long, Int)] =
    if info < 24 then Right((info.toLong, i))
    else
      val width = info match
        case 24 => 1
        case 25 => 2
        case 26 => 4
        case 27 => 8
        case _  => -1
      if width < 0 then Left(Error.Unsupported)
      else
        slice(bytes, i, width.toLong).flatMap { (chunk, j) =>
          unsigned(chunk) match
            case None    => Left(Error.Overflow)
            case Some(n) => Right((n, j))
        }

  private def unsigned(bytes: Chunk[Byte]): Option[Long] =
    bytes.foldLeft[Option[Long]](Some(0L)) { (acc, b) =>
      acc.flatMap { n =>
        val next = (n << 8) | (b & 0xff).toLong
        if n > (Long.MaxValue >> 8) then None else Some(next)
      }
    }

  private def slice(bytes: Chunk[Byte], i: Int, n: Long): Either[Error, (Chunk[Byte], Int)] =
    if n < 0 || n > Int.MaxValue then Left(Error.Overflow)
    else if i < 0 || i > bytes.length || n > (bytes.length - i).toLong then Left(Error.Truncated)
    else
      val take = n.toInt
      Right((bytes.slice(i, i + take), i + take))

  private def at(bytes: Chunk[Byte], i: Int): Either[Error, Int] =
    bytes.lift(i).map(_ & 0xff).toRight(Error.Truncated)

  private def utf8(bytes: Chunk[Byte]): Either[Error, String] =
    val decoder = StandardCharsets.UTF_8.newDecoder()
    decoder.onMalformedInput(CodingErrorAction.REPORT)
    decoder.onUnmappableCharacter(CodingErrorAction.REPORT)
    scala.util
      .Try(decoder.decode(java.nio.ByteBuffer.wrap(bytes.toArray)).toString)
      .toEither
      .left
      .map {
        case _: CharacterCodingException => Error.BadUtf8
        case _                           => Error.BadUtf8
      }
end Cbor
