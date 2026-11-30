package heddle.mcp.apps.host

import heddle.mcp.protocol.CanonicalArgs
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, NonEmptyChunk}

/** A path inside an arguments object. Each segment is one object key. There is no dotted string and no wildcard. */
opaque type FieldPath = NonEmptyChunk[String]

object FieldPath:
  def from(segments: Chunk[String]): Option[FieldPath] =
    NonEmptyChunk.fromChunk(segments).filter(_.forall(segment => segment.nonEmpty && !segment.contains('\u0000')))

  extension (path: FieldPath)
    def segments: NonEmptyChunk[String]                    = path
    private[host] def lookup(root: Json.Obj): Option[Json] =
      val head = path.head
      path.tail.foldLeft(root.get(head)) { (found, key) =>
        found.flatMap {
          case obj: Json.Obj => obj.get(key)
          case _             => None
        }
      }
end FieldPath

/** A filesystem-shaped path after rejecting the forms that escape a prefix: `..`, `.`, an empty segment, a backslash.
  * Matching is on these segments, so `/repo` does not cover `/repository`.
  */
final case class CanonicalPath(absolute: Boolean, segments: Vector[String]):
  def render: String =
    val body = segments.mkString("/")
    if absolute then s"/$body" else body

  /** `path` is this prefix, or a path under it. A relative path is not under an absolute one. */
  def covers(path: CanonicalPath): Boolean =
    absolute == path.absolute && path.segments.startsWith(segments)
end CanonicalPath

object CanonicalPath:
  def from(raw: String): Option[CanonicalPath] =
    if raw.isEmpty || raw.exists(c => c == '\u0000' || c == '\\' || c == '\n' || c == '\r') then None
    else if raw.contains("//") then None
    else
      val absolute = raw.startsWith("/")
      val parts    = raw.split("/", -1).toVector.filter(_.nonEmpty)
      if parts.isEmpty || parts.exists(part => part == "." || part == "..") then None
      else Some(CanonicalPath(absolute, parts))

/** One check against canonical arguments. The three forms are equality, a path prefix, and a finite set. None of them
  * is a regular expression.
  */
enum ArgMatcher:
  case Eq(path: FieldPath, value: Json)
  case PathPrefix(path: FieldPath, prefix: CanonicalPath)
  case OneOf(path: FieldPath, values: NonEmptyChunk[Json])

  def admits(arguments: Json.Obj): Boolean =
    val root = CanonicalArgs.obj(arguments)
    this match
      case Eq(path, value) =>
        path.lookup(root).exists(found => CanonicalArgs(found) == CanonicalArgs(value))
      case PathPrefix(path, prefix) =>
        path.lookup(root) match
          case Some(Json.Str(raw)) => CanonicalPath.from(raw).exists(prefix.covers)
          case _                   => false
      case OneOf(path, values) =>
        path.lookup(root).exists { found =>
          val canonical = CanonicalArgs(found)
          values.exists(value => CanonicalArgs(value) == canonical)
        }

  def normalized: ArgMatcher = this match
    case Eq(path, value)     => Eq(path, CanonicalArgs(value))
    case prefix: PathPrefix  => prefix
    case OneOf(path, values) => OneOf(path, values.map(CanonicalArgs(_)))
end ArgMatcher

/** What an allow-for-session or allow-until-revoked answer stores. `Exact` is the canonical arguments of the call the
  * person approved. `Match` is the conjunction of the matchers they picked. There is no pattern that means any
  * arguments.
  */
enum GrantPattern:
  case Exact(arguments: Json.Obj)
  case Match(all: NonEmptyChunk[ArgMatcher])

  /** `arguments` satisfy this pattern. The check uses [[heddle.mcp.protocol.CanonicalArgs]], not the raw object. */
  def admits(arguments: Json.Obj): Boolean =
    val canonical = CanonicalArgs.obj(arguments)
    this match
      case Exact(stored) => CanonicalArgs.obj(stored) == canonical
      case Match(all)    => all.forall(_.admits(canonical))

  def normalized: GrantPattern = this match
    case Exact(arguments) => Exact(CanonicalArgs.obj(arguments))
    case Match(all)       => Match(all.map(_.normalized))
end GrantPattern

object GrantPattern:
  /** The pattern of an approval that named no matcher: these canonical arguments, and no others. */
  def exact(arguments: Json.Obj): GrantPattern = Exact(CanonicalArgs.obj(arguments))

  def toJson(pattern: GrantPattern): Json = pattern.normalized match
    case Exact(arguments) =>
      Json.Obj("type" -> Json.Str("exact"), "arguments" -> arguments)
    case Match(all) =>
      Json.Obj("type" -> Json.Str("match"), "all" -> Json.Arr(all.map(matcherJson)))

  def fromJson(json: Json): Either[GrantStoreError, GrantPattern] = json match
    case obj: Json.Obj =>
      obj.get("type") match
        case Some(Json.Str("exact")) =>
          obj.get("arguments") match
            case Some(args: Json.Obj) => Right(exact(args))
            case _                    => Left(GrantStoreError.Undecodable)
        case Some(Json.Str("match")) =>
          obj.get("all") match
            case Some(Json.Arr(rows)) =>
              rows
                .foldLeft[Either[GrantStoreError, Chunk[ArgMatcher]]](Right(Chunk.empty)) { (acc, row) =>
                  acc.flatMap(soFar => matcher(row).map(soFar :+ _))
                }
                .flatMap(parsed => NonEmptyChunk.fromChunk(parsed).map(Match(_)).toRight(GrantStoreError.Undecodable))
            case _ => Left(GrantStoreError.Undecodable)
        case _ => Left(GrantStoreError.Undecodable)
    case _ => Left(GrantStoreError.Undecodable)

  given JsonCodec[GrantPattern] =
    JsonCodec[Json].transformOrFail(fromJson(_).left.map(_.toString), toJson)

  private def matcherJson(matcher: ArgMatcher): Json = matcher.normalized match
    case ArgMatcher.Eq(path, value) =>
      Json.Obj("type" -> Json.Str("eq"), "path" -> pathJson(path), "value" -> value)
    case ArgMatcher.PathPrefix(path, prefix) =>
      Json.Obj("type" -> Json.Str("pathPrefix"), "path" -> pathJson(path), "prefix" -> Json.Str(prefix.render))
    case ArgMatcher.OneOf(path, values) =>
      Json.Obj("type" -> Json.Str("oneOf"), "path" -> pathJson(path), "values" -> Json.Arr(values))

  private def pathJson(path: FieldPath): Json.Arr =
    Json.Arr(path.segments.map(Json.Str(_)))

  private def matcher(json: Json): Either[GrantStoreError, ArgMatcher] = json match
    case obj: Json.Obj =>
      fieldPath(obj).flatMap { path =>
        obj.get("type") match
          case Some(Json.Str("eq")) =>
            obj.get("value").map(value => ArgMatcher.Eq(path, value)).toRight(GrantStoreError.Undecodable)
          case Some(Json.Str("pathPrefix")) =>
            obj.get("prefix") match
              case Some(Json.Str(raw)) =>
                CanonicalPath.from(raw).map(ArgMatcher.PathPrefix(path, _)).toRight(GrantStoreError.Undecodable)
              case _ => Left(GrantStoreError.Undecodable)
          case Some(Json.Str("oneOf")) =>
            obj.get("values") match
              case Some(Json.Arr(values)) =>
                NonEmptyChunk.fromChunk(values).map(ArgMatcher.OneOf(path, _)).toRight(GrantStoreError.Undecodable)
              case _ => Left(GrantStoreError.Undecodable)
          case _ => Left(GrantStoreError.Undecodable)
      }
    case _ => Left(GrantStoreError.Undecodable)

  private def fieldPath(obj: Json.Obj): Either[GrantStoreError, FieldPath] =
    obj.get("path") match
      case Some(Json.Arr(rows)) =>
        rows
          .foldLeft[Either[GrantStoreError, Chunk[String]]](Right(Chunk.empty)) { (acc, row) =>
            acc.flatMap { soFar =>
              row match
                case Json.Str(segment) => Right(soFar :+ segment)
                case _                 => Left(GrantStoreError.Undecodable)
            }
          }
          .flatMap(segments => FieldPath.from(segments).toRight(GrantStoreError.Undecodable))
      case _ => Left(GrantStoreError.Undecodable)
end GrantPattern

/** The choice the reference host's consent dialog encodes in `consent-pattern`. An unreadable token is
  * [[GrantPattern.exact]] of these arguments, never a match of anything.
  *
  * `eq:N`, `prefix:N`, and `oneof:N` name the Nth field of the canonical object, counting from zero. `prefix` uses that
  * field's string when it is a [[heddle.mcp.apps.host.CanonicalPath]]. `oneof` uses that value plus `extra`, one JSON
  * value per entry. A bad index, a non-path prefix, or an extra that is not JSON falls back to exact.
  */
object PatternChoice:
  def from(arguments: Json.Obj, token: String, extra: Chunk[String]): GrantPattern =
    val canonical = CanonicalArgs.obj(arguments)
    val fields    = canonical.fields
    split(token) match
      case None              => GrantPattern.Exact(canonical)
      case Some("exact", _)  => GrantPattern.Exact(canonical)
      case Some(kind, index) =>
        if index < 0 || index >= fields.length then GrantPattern.Exact(canonical)
        else
          val (name, value) = fields(index)
          FieldPath.from(Chunk(name)) match
            case None       => GrantPattern.Exact(canonical)
            case Some(path) =>
              kind match
                case "eq"     => GrantPattern.Match(NonEmptyChunk(ArgMatcher.Eq(path, value)))
                case "prefix" =>
                  value match
                    case Json.Str(raw) =>
                      CanonicalPath.from(raw) match
                        case Some(prefix) => GrantPattern.Match(NonEmptyChunk(ArgMatcher.PathPrefix(path, prefix)))
                        case None         => GrantPattern.Exact(canonical)
                    case _ => GrantPattern.Exact(canonical)
                case "oneof" =>
                  extras(extra) match
                    case None         => GrantPattern.Exact(canonical)
                    case Some(parsed) =>
                      val values = NonEmptyChunk.single(value) ++ parsed
                      GrantPattern.Match(NonEmptyChunk.single(ArgMatcher.OneOf(path, values)))
                case _ => GrantPattern.Exact(canonical)

  private def split(token: String): Option[(String, Int)] =
    if token == "exact" then Some(("exact", 0))
    else
      val colon = token.indexOf(':')
      if colon <= 0 || colon == token.length - 1 then None
      else
        val kind  = token.substring(0, colon)
        val index = token.substring(colon + 1).toIntOption
        index.map(kind -> _)

  private def extras(lines: Chunk[String]): Option[Chunk[Json]] =
    lines.foldLeft[Option[Chunk[Json]]](Some(Chunk.empty)) { (acc, line) =>
      acc.flatMap { soFar =>
        line.fromJson[Json].toOption.map(soFar :+ _)
      }
    }
end PatternChoice
