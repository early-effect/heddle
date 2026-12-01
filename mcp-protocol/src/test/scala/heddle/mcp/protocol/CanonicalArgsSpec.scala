package heddle.mcp.protocol

import zio.Chunk
import zio.json.ast.Json
import zio.test.*

/** Canonical arguments are what a grant and a step-up hash compare. The attacks are key order, trailing zeros, and a
  * duplicated key.
  */
object CanonicalArgsSpec extends ZIOSpecDefault:
  def spec = suite("CanonicalArgs")(
    test("object keys are sorted and a duplicated key keeps the first value") {
      val raw = Json.Obj(
        Chunk(
          "path" -> Json.Str("/etc"),
          "repo" -> Json.Str("heddle"),
          "path" -> Json.Str("/safe"),
        )
      )
      val one = CanonicalArgs.obj(Json.Obj("repo" -> Json.Str("heddle"), "path" -> Json.Str("/etc")))
      assertTrue(CanonicalArgs.obj(raw) == one, CanonicalArgs.hash(raw) == CanonicalArgs.hash(one))
    },
    test("1 and 1.0 are the same value, and 10 stays 10") {
      val whole = Json.Obj("n" -> Json.Num(1), "ten" -> Json.Num(10))
      val frac  = Json.Obj("ten" -> Json.Num(BigDecimal("10.0")), "n" -> Json.Num(BigDecimal("1.0")))
      val sci   = Json.Obj("n" -> Json.Num(1), "ten" -> Json.Num(BigDecimal("1E+1")))
      assertTrue(
        CanonicalArgs(whole) == CanonicalArgs(frac),
        CanonicalArgs.hash(whole) == CanonicalArgs.hash(frac),
        CanonicalArgs(whole) == CanonicalArgs(sci),
        CanonicalArgs(Json.Num(BigDecimal("1.50"))) == Json.Num(BigDecimal("1.5")),
      )
    },
    test("array order is kept and a non-object is an empty object") {
      val items = Json.Arr(Json.Num(1), Json.Num(1.0))
      assertTrue(
        CanonicalArgs(items) == Json.Arr(Json.Num(1), Json.Num(1)),
        CanonicalArgs.obj(Json.Str("nope")) == Json.Obj(),
        CanonicalArgs(Json.Str("A")) == Json.Str("A"),
      )
    },
  )
