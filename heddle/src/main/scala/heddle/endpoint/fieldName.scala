package heddle.endpoint

import scala.annotation.StaticAnnotation

/** The name a product field has in its derived [[Schema]], in place of its Scala name.
  *
  * The schema is the wire contract: OpenAPI documents it and MCP reads tool arguments by it, so the name must be the
  * one the body codec writes. A derived zio-json codec renames with `@jsonField`, and `Schema.derived` refuses to
  * compile when that name and the schema's differ.
  *
  * {{{
  * final case class Limits(
  *     @fieldName("bounceRateBps") @jsonField("bounceRateBps") emailBounceRateBps: Option[Int]
  * ) derives Schema, JsonCodec
  * }}}
  */
final case class fieldName(name: String) extends StaticAnnotation
