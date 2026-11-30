package heddle.mcp

import heddle.mcp.protocol.{Resource, ResourceContents}
import zio.stream.ZStream
import zio.{Chunk, Ref, ZIO}

/** A view resource whose body is a `Ref`, plus a stream that keeps it current.
  *
  * `follow` writes each element, then calls [[Mcp.resourceUpdated]]. A subscribed session hears
  * `notifications/resources/updated` and the view reads the body with `resources/read`. There is no poll, and session
  * facts are not pushed with `host-context-changed`.
  *
  * The host only forwards that notification when `serverResources.subscribe` is on. That flag is experimental. The spec
  * field is added later.
  *
  * `follow` runs the stream to completion in the caller's scope. Fork an unending stream in the server scope.
  *
  * {{{
  * LiveCard.follow(mcp, "ui://board/bill", body, ticks)(n => s"<p>$n</p>")
  * }}}
  */
object LiveCard:
  /** `resources/read` returns whatever `body` holds. */
  def text(resource: Resource, body: Ref[String]): ServedResource[Any] =
    ServedResource(
      resource,
      body.get.map(text => Chunk(ResourceContents.Text(resource.uri, resource.mimeType, text, None))),
    )

  def follow[R, E, A](mcp: Mcp[R], uri: String, body: Ref[String], stream: ZStream[R, E, A])(
      render: A => String
  ): ZIO[R, E, Unit] =
    stream.runForeach { value =>
      body.set(render(value)) *> mcp.resourceUpdated(uri)
    }
end LiveCard
