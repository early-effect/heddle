package heddle

import zio.*
import zio.json.DecoderOps
import zio.json.EncoderOps
import zio.json.ast.Json
import zio.json.jsonField
import zio.test.*

final case class Rated(@fieldName("rate_bps") @jsonField("rate_bps") rateBps: Int) derives Schema, JsonCodec

object OpArgsSpec extends ZIOSpecDefault:
  def spec =
    suite("OpArgs")(
      test("flattens path, query, and JSON body fields"):
        val ep = Endpoint
          .post("items" / int("id"))
          .query[String]("q")
          .in[NewItem]
          .out[Item]
        OpArgs.inputSchema(ep.doc) match
          case Left(err)                                    => assertNever(err.message)
          case Right(SchemaDoc.Object(_, fields, required)) =>
            assertTrue(
              fields.map(_.name) == List("id", "q", "name"),
              required.contains("id"),
              required.contains("q"),
              required.contains("name"),
            )
          case Right(_) => assertTrue(false)
      ,
      test("fails on path and body name collision"):
        val ep = Endpoint.post("items" / int("name")).in[NewItem].out[Item]
        OpArgs.inputSchema(ep.doc) match
          case Left(err) => assertTrue(err == OpArgsError.NameCollision(List("name")))
          case Right(_)  => assertTrue(false)
      ,
      test("nestBody keeps the body as one property"):
        val ep = Endpoint.post("items" / int("name")).in[NewItem].out[Item].nestBody
        OpArgs.inputSchema(ep.doc) match
          case Right(SchemaDoc.Object(_, fields, _)) =>
            assertTrue(fields.map(_.name) == List("name", "NewItem"))
          case _ => assertTrue(false)
      ,
      test("empty input schema is a closed object"):
        val ep = Endpoint.get("items").out[Item]
        OpArgs.inputSchema(ep.doc).map(_.jsonSchema.toJson) match
          case Right(json) =>
            assertTrue(json.contains("\"additionalProperties\":false"), json.contains("\"type\":\"object\""))
          case Left(_) => assertTrue(false)
      ,
      test("request builds path, query, and body"):
        val ep = Endpoint
          .post("items" / int("id"))
          .query[String]("q")
          .in[NewItem]
          .out[Item]
        val args = Json.Obj(
          "id"   -> Json.Num(7),
          "q"    -> Json.Str("x"),
          "name" -> Json.Str("ada"),
        )
        OpArgs.request(ep.doc, args) match
          case Left(err)  => assertNever(err.message)
          case Right(req) =>
            assertTrue(
              req.method == Method.POST,
              req.path.render == "/items/7",
              req.query.get("q").contains("x"),
              req.body.text.is(_.some).contains("ada"),
            )
      ,
      test("a renamed body field is a tool argument under its wire name, and the body decodes"):
        val ep = Endpoint.post("rates").in[Rated].out[Item]
        (OpArgs.inputSchema(ep.doc), OpArgs.request(ep.doc, Json.Obj("rate_bps" -> Json.Num(40)))) match
          case (Right(SchemaDoc.Object(_, fields, _)), Right(req)) =>
            assertTrue(
              fields.map(_.name) == List("rate_bps"),
              req.body.text.flatMap(_.fromJson[Rated].toOption).contains(Rated(40)),
            )
          case other => assertNever(other.toString)
      ,
      test("GET with JSON out is promotable; HTML and event streams are not"):
        val json = Endpoint.get("items").out[Item]
        val page = Endpoint.get("page").out[Html]
        val sse  = Endpoint.get("stream").out[EventStream]
        assertTrue(OpArgs.promotable(json.doc), !OpArgs.promotable(page.doc), !OpArgs.promotable(sse.doc))
      ,
      test("a request header is not a tool argument"):
        val ep  = Endpoint.get("who").header[String]("X-User").out[String]
        val req = Request.get("/who").withHeader("X-User", "ada")
        OpArgs.arguments(ep.doc, req) match
          case Left(err)  => assertNever(err.message)
          case Right(obj) => assertTrue(obj.get("X-User").isEmpty)
      ,
      test("a response header is not promotable"):
        val ep = Endpoint.get("t").out[String].outHeader[EntityTag]
        assertTrue(!OpArgs.promotable(ep.doc), ep.doc.successHeader.contains("ETag")),
    ) @@ TestAspect.timeout(5.seconds)
