package heddle.oauth.passkey

import zio.Chunk
import zio.json.*
import zio.json.ast.Json

import java.nio.charset.StandardCharsets

/** Why the assertion bytes are not a WebAuthn `get` assertion. */
enum AssertionError:
  case NotObject
  case Missing(field: String)
  case NotText(field: String)
  case Encoding(field: String)
  case AuthenticatorData
  case ClientData

/** `authenticatorData` without the trailing extension or attested credential the signature still covers. */
final case class AuthenticatorData(rpIdHash: Chunk[Byte], userPresent: Boolean, userVerified: Boolean, signCount: Long)

/** The three fields the ceremony checks. The signature is over the original bytes, not a re-encoding of this value. */
final case class ClientData(kind: String, challenge: Chunk[Byte], origin: String)

/** One authenticator assertion, as the step-up `_meta` carries it: base64url fields, not a re-encoded CBOR. */
final case class Assertion(
    credentialId: Chunk[Byte],
    authenticatorData: Chunk[Byte],
    clientDataJson: Chunk[Byte],
    signature: Chunk[Byte],
    userHandle: Option[Chunk[Byte]],
)

private[passkey] object Assertion:
  private val Up: Int = 0x01
  private val Uv: Int = 0x04

  def parse(json: Json): Either[AssertionError, Assertion] =
    json match
      case obj: Json.Obj =>
        for
          id     <- bytes(obj, "credentialId")
          auth   <- bytes(obj, "authenticatorData")
          client <- bytes(obj, "clientDataJSON")
          sig    <- bytes(obj, "signature")
          handle <- optionalBytes(obj, "userHandle")
        yield Assertion(id, auth, client, sig, handle)
      case _ => Left(AssertionError.NotObject)

  def authenticator(bytes: Chunk[Byte]): Either[AssertionError, AuthenticatorData] =
    if bytes.length < 37 then Left(AssertionError.AuthenticatorData)
    else
      val flags = bytes.lift(32).map(_ & 0xff).getOrElse(0)
      count(bytes) match
        case None    => Left(AssertionError.AuthenticatorData)
        case Some(n) =>
          Right(
            AuthenticatorData(
              bytes.take(32),
              userPresent = (flags & Up) != 0,
              userVerified = (flags & Uv) != 0,
              signCount = n,
            )
          )

  def client(bytes: Chunk[Byte]): Either[AssertionError, ClientData] =
    B64.utf8(bytes).left.map(_ => AssertionError.ClientData).flatMap { text =>
      text.fromJson[Json] match
        case Right(obj: Json.Obj) =>
          for
            kind      <- textField(obj, "type")
            challenge <- textField(obj, "challenge")
              .flatMap(raw => B64.decode(raw).left.map(_ => AssertionError.Encoding("challenge")))
            origin <- textField(obj, "origin")
          yield ClientData(kind, challenge, origin)
        case _ => Left(AssertionError.ClientData)
    }

  private def count(bytes: Chunk[Byte]): Option[Long] =
    val parts = (33 to 36).toList.map(i => bytes.lift(i).map(_ & 0xff))
    parts.foldLeft[Option[Long]](Some(0L)) { (acc, part) =>
      acc.flatMap(n => part.map(b => (n << 8) | b.toLong))
    }

  private def bytes(obj: Json.Obj, field: String): Either[AssertionError, Chunk[Byte]] =
    textField(obj, field).flatMap(raw => B64.decode(raw).left.map(_ => AssertionError.Encoding(field)))

  private def optionalBytes(obj: Json.Obj, field: String): Either[AssertionError, Option[Chunk[Byte]]] =
    obj.get(field) match
      case None              => Right(None)
      case Some(Json.Null)   => Right(None)
      case Some(Json.Str(s)) => B64.decode(s).left.map(_ => AssertionError.Encoding(field)).map(Some(_))
      case Some(_)           => Left(AssertionError.NotText(field))

  private def textField(obj: Json.Obj, field: String): Either[AssertionError, String] =
    obj.get(field) match
      case Some(Json.Str(s)) => Right(s)
      case Some(_)           => Left(AssertionError.NotText(field))
      case None              => Left(AssertionError.Missing(field))
end Assertion

private[passkey] object B64:
  def decode(raw: String): Either[AssertionError, Chunk[Byte]] =
    val body = raw.stripSuffix("==").stripSuffix("=")
    body.indexWhere(c => !(c.isLetterOrDigit && c < 128 || c == '-' || c == '_')) match
      case -1 if body.length % 4 == 1 => Left(AssertionError.Encoding("base64url"))
      case -1 =>
        scala.util.Try(java.util.Base64.getUrlDecoder.decode(body)) match
          case scala.util.Success(out) => Right(Chunk.fromArray(out))
          case scala.util.Failure(_)   => Left(AssertionError.Encoding("base64url"))
      case _ => Left(AssertionError.Encoding("base64url"))

  def encode(bytes: Chunk[Byte]): String =
    java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(bytes.toArray)

  def utf8(bytes: Chunk[Byte]): Either[Unit, String] =
    scala.util
      .Try(new String(bytes.toArray, StandardCharsets.UTF_8))
      .toEither
      .left
      .map(_ => ())
      .flatMap { text =>
        val back = Chunk.fromArray(text.getBytes(StandardCharsets.UTF_8))
        if back == bytes then Right(text) else Left(())
      }

  def utf8(text: String): Chunk[Byte] =
    Chunk.fromArray(text.getBytes(StandardCharsets.UTF_8))

  /** Lengths differ, or any byte differs. Not a short-circuit compare. */
  def same(left: Chunk[Byte], right: Chunk[Byte]): Boolean =
    if left.length != right.length then false
    else
      val diff = left.zip(right).foldLeft(0) { case (acc, (a, b)) => acc | ((a ^ b) & 0xff) }
      diff == 0
end B64
