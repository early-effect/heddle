package heddle.mcp.apps.host

import heddle.mcp.protocol.CanonicalArgs
import zio.json.ast.Json
import zio.test.*
import zio.{Chunk, NonEmptyChunk}

/** Patterns match canonical arguments. A prefix is segments, not a string prefix, and nothing here is a regex. */
object ArgPatternSpec extends ZIOSpecDefault:
  private val repo = FieldPath.from(Chunk("repo"))
  private val path = FieldPath.from(Chunk("path"))

  private def eq(path: FieldPath, value: Json): GrantPattern =
    GrantPattern.Match(NonEmptyChunk.single(ArgMatcher.Eq(path, value)))

  def spec = suite("ArgPattern")(
    test("exact approval is these canonical arguments, never any") {
      val approved   = Json.Obj("n" -> Json.Num(1), "repo" -> Json.Str("heddle"))
      val pattern    = GrantPattern.exact(approved)
      val same       = Json.Obj("repo" -> Json.Str("heddle"), "n" -> Json.Num(BigDecimal("1.0")))
      val duplicated = Json.Obj(
        Chunk("repo" -> Json.Str("heddle"), "n" -> Json.Num(1), "repo" -> Json.Str("other"))
      )
      assertTrue(
        pattern.admits(same),
        pattern.admits(duplicated),
        !pattern.admits(Json.Obj("repo" -> Json.Str("other"), "n" -> Json.Num(1))),
        !pattern.admits(Json.Obj()),
      )
    },
    test("equality ignores extra fields, and a path prefix does not match a longer name or ..") {
      (repo, path, CanonicalPath.from("/repo")) match
        case (Some(repoPath), Some(filePath), Some(prefix)) =>
          val args = Json.Obj("repo" -> Json.Str("heddle"), "path" -> Json.Str("/repo/src"))
          val file = GrantPattern.Match(NonEmptyChunk.single(ArgMatcher.PathPrefix(filePath, prefix)))
          assertTrue(
            eq(repoPath, Json.Str("heddle")).admits(args),
            !eq(repoPath, Json.Str("other")).admits(args),
            file.admits(args),
            file.admits(Json.Obj("path" -> Json.Str("/repo"))),
            !file.admits(Json.Obj("path" -> Json.Str("/repository"))),
            !file.admits(Json.Obj("path" -> Json.Str("/repo/../etc"))),
            CanonicalPath.from("/repo/../etc").isEmpty,
            CanonicalPath
              .from("repo/file")
              .flatMap(rel => CanonicalPath.from("/repo").map(_.covers(rel)))
              .contains(false),
            CanonicalPath.from("//etc").isEmpty,
            CanonicalPath.from("a\\b").isEmpty,
            FieldPath.from(Chunk("")).isEmpty,
            FieldPath.from(Chunk("a\u0000")).isEmpty,
          )
        case _ => assertTrue(false)
    },
    test("one of is a finite set of canonical values") {
      path match
        case None           => assertTrue(false)
        case Some(filePath) =>
          val allowed = GrantPattern.Match(
            NonEmptyChunk.single(
              ArgMatcher.OneOf(filePath, NonEmptyChunk(Json.Str("/repo"), Json.Str("/repo/src")))
            )
          )
          assertTrue(
            allowed.admits(Json.Obj("path" -> Json.Str("/repo/src"))),
            !allowed.admits(Json.Obj("path" -> Json.Str("/repo/src/File.scala"))),
            !allowed.admits(Json.Obj("path" -> Json.Num(1))),
          )
    },
    test("an unreadable choice is exact, and a pattern round-trips") {
      val args    = Json.Obj("path" -> Json.Str("/repo/src"), "n" -> Json.Num(1))
      val exact   = PatternChoice.from(args, "nope", Chunk.empty)
      val garbage = PatternChoice.from(args, "oneof:0", Chunk("not json"))
      val prefix  = PatternChoice.from(args, "prefix:1", Chunk.empty)
      val decoded = GrantPattern.fromJson(GrantPattern.toJson(prefix))
      assertTrue(
        exact == GrantPattern.exact(args),
        garbage == GrantPattern.exact(args),
        prefix.admits(Json.Obj("path" -> Json.Str("/repo/src/File.scala"))),
        !prefix.admits(Json.Obj("path" -> Json.Str("/repository"))),
        decoded == Right(prefix.normalized),
        GrantPattern.fromJson(Json.Obj("type" -> Json.Str("any"))).isLeft,
      )
    },
    test("the canonical hash does not change when only order or a trailing zero changes") {
      val left  = Json.Obj("n" -> Json.Num(1), "path" -> Json.Str("/safe"))
      val right = Json.Obj("path" -> Json.Str("/safe"), "n" -> Json.Num(1.0))
      assertTrue(CanonicalArgs.hash(left) == CanonicalArgs.hash(right))
    },
  )
end ArgPatternSpec
