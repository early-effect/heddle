package heddle.endpoint

import scala.annotation.StaticAnnotation

/** The name a product field has in its derived [[Schema]], in place of its Scala name.
  *
  * The schema is the wire contract: OpenAPI documents it and MCP reads tool arguments by it. `Schema.derived` reads
  * zio-json's `@jsonField` as this annotation, so a field a derived `JsonCodec` renames needs nothing more. Use
  * `@fieldName` when the codec is not derived from `@jsonField`. A field with both does not compile unless they agree.
  *
  * {{{
  * final case class Limits(@jsonField("bounceRateBps") emailBounceRateBps: Option[Int]) derives Schema, JsonCodec
  * }}}
  */
final case class fieldName(name: String) extends StaticAnnotation
