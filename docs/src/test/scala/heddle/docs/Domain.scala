package heddle.docs

import ascent.*
import ascent.dsl.*
import heddle.*
import heddle.docs.ui.Hub
import specular.*
import specular.ziotest.DocSpecSuite
import zio.*
import zio.json.*
import zio.test.*

object Domain extends DocSpecSuite:

  def doc = page("Domain is data")(
    illustration {
      Hub.mount(
        E.p(Hub.Lead, "A hub starts as types, not as routes."),
        E.p(
          Hub.Copy,
          E.code("Schema"),
          " is what every host will read: JSON codecs, OpenAPI components, MCP tool arguments, and (later) CLI flags. ",
          E.code("JsonCodec"),
          " is how bytes move. Core never parses a user body except through ",
          E.code("JsonCodec"),
          ".",
        ),
      )
    }.assert(_ => assertTrue(true)),
    illustrationIO(Hub.Lives.schemaPoster).live.withMountKey(InteractiveRegistry.SchemaPoster),
    illustration {
      Hub.mount(
        E.h2(Hub.H2, "The box office"),
        E.p(
          Hub.Copy,
          "The running example in this repo is a box office. Three bills. That is enough to host humans, systems, and agents.",
        ),
      )
    }.assert(_ => assertTrue(true)),
    section("The types")(
      md"""
```scala
final case class Show(id: Int, title: String, remaining: Int) derives Schema, JsonCodec
final case class Party(showId: Int, size: Int) derives Schema, JsonCodec
final case class NotFound(message: String) derives Schema, JsonCodec
```
"""
    ),
    section("Why Schema exists")(
      md"""
`derives Schema` is not documentation theater. `Show` becomes:

- the JSON object `{"id":1,"title":"Evening bill","remaining":12}` on the wire
- `components.schemas.Show` in OpenAPI
- the result schema of `get_show` for MCP
- the shape a future CLI would print and parse

Change the type. Every host moves. That is the point of a compiler.

[Operations are an AST](operations-are-an-ast.html) turns these types into `Endpoint`s.
"""
    ),
    section("Renaming a field")(
      md"""
A field's schema name is its Scala name unless `@fieldName` gives it another. That name is what
OpenAPI documents and what MCP reads a tool argument by, so it has to be the name on the wire. A
derived `JsonCodec` writes it with `@jsonField`, and `Schema.derived` does not compile when a
`@jsonField` disagrees with the schema name, including a `@jsonField` with no `@fieldName`.

```scala
final case class Seats(@fieldName("seats_left") @jsonField("seats_left") remaining: Int)
    derives Schema, JsonCodec
```
""",
      exampleZIO {
        val names = summon[Schema[Seats]].doc match
          case SchemaDoc.Object(_, fields, _) => fields.map(_.name)
          case _                              => Nil
        ZIO.succeed((names, Seats(12).toJson))
      }.assert { case (schemaNames, json) =>
        assertTrue(schemaNames == List("seats_left"), json == """{"seats_left":12}""")
      },
    ),
  )

  final case class Seats(@fieldName("seats_left") @jsonField("seats_left") remaining: Int) derives Schema, JsonCodec
end Domain
