package heddle.mcp.protocol

import zio.Chunk
import zio.json.*
import zio.json.ast.Json

import java.nio.charset.StandardCharsets

/** One JSON value the way a grant and a step-up challenge see it.
  *
  * Object keys are sorted. A repeated key keeps the first value, which is the value [[zio.json.ast.Json.Obj.get]]
  * returns, so a later duplicate cannot approve one path and execute another. Numbers compare without trailing zeros
  * (`1` and `1.0` are the same value). Array order is kept. Strings are not case-folded and not normalized: there is no
  * transform a caller can aim at the matcher.
  */
object CanonicalArgs:
  def apply(json: Json): Json = json match
    case Json.Obj(fields) => obj(Json.Obj(fields))
    case Json.Arr(items)  => Json.Arr(items.map(apply))
    case Json.Num(n)      => Json.Num(normalize(n))
    case other            => other

  /** `json` as an object. A non-object becomes an empty object: it matches no field and no exact object that had one.
    */
  def obj(json: Json): Json.Obj = json match
    case Json.Obj(fields) =>
      val first = fields.foldLeft(Map.empty[String, Json]) { case (acc, (key, value)) =>
        if acc.contains(key) then acc else acc.updated(key, apply(value))
      }
      val ordered = first.keys.toList.sorted.flatMap(key => first.get(key).map(key -> _))
      Json.Obj(Chunk.fromIterable(ordered))
    case _ => Json.Obj()

  /** SHA-256 of the canonical JSON text. The challenge binds this, not the raw object. */
  def hash(json: Json): String =
    Sha256.hex(Chunk.fromArray(apply(json).toJson.getBytes(StandardCharsets.UTF_8)))

  private def normalize(n: BigDecimal): BigDecimal =
    val plain  = n.bigDecimal.stripTrailingZeros
    val scaled = if plain.scale < 0 then plain.setScale(0) else plain
    BigDecimal(scaled)
end CanonicalArgs
