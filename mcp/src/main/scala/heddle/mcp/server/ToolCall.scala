package heddle.mcp.server

import scala.annotation.unused

import heddle.endpoint.{BodyCodec, BodyError, BoundOp, Hint, OpArgs, OpArgsError, Payload, SchemaJson}
import heddle.error.HeddleError
import heddle.http.header.Headers
import heddle.mcp.{McpBuildError, ToolShapes}
import heddle.mcp.protocol.{CallToolResult, ContentBlock, Structured, Tool, ToolAnnotations, ToolName}
import zio.json.*
import zio.json.ast.Json
import zio.{Chunk, ZIO}

/** One tool a server lists and runs. Its own failures are `isError` results, never JSON-RPC errors. */
trait ToolCall[-R]:
  def tool: Tool
  def call(args: Json.Obj, headers: Headers): ZIO[R, Nothing, CallToolResult]

  /** `meta` is the request `_meta`. The default ignores it. A step-up tool does not. */
  def call(args: Json.Obj, headers: Headers, @unused meta: Json.Obj): ZIO[R, Nothing, CallToolResult] =
    call(args, headers)
end ToolCall

object ToolCall:
  def apply[R](t: Tool)(run: (Json.Obj, Headers) => ZIO[R, Nothing, CallToolResult]): ToolCall[R] =
    new ToolCall[R]:
      val tool: Tool                                                              = t
      def call(args: Json.Obj, headers: Headers): ZIO[R, Nothing, CallToolResult] = run(args, headers)

  /** A bound operation as a tool: arguments become the request, the typed output becomes `structuredContent`. */
  def bound[R, In, Err, Out](op: BoundOp[R, In, Err, Out]): Either[McpBuildError, ToolCall[R]] =
    val doc         = op.endpoint.doc
    val jsonSuccess =
      doc.responses.exists(r => r.status.isSuccess && r.schema.isDefined && r.contentType.exists(_.isJson))
    doc.successHeader match
      case Some(name)           => Left(McpBuildError.NotPromotable(doc.toolName, OpArgsError.ResponseHeader(name)))
      case None if !jsonSuccess =>
        Left(McpBuildError.NotPromotable(doc.toolName, OpArgsError.NonJsonSuccess))
      case None =>
        for
          name   <- ToolName.from(doc.toolName).left.map(McpBuildError.InvalidToolName(doc.toolName, _))
          schema <- OpArgs.inputSchema(doc).left.map(McpBuildError.NotPromotable(doc.toolName, _))
          input  <- objectSchema(SchemaJson.render(schema), doc.toolName)
        yield
          val out = ToolShapes.output(doc)
          val err = ToolShapes.error(doc)
          val t   = Tool(
            name = name,
            description = doc.description.orElse(doc.summary),
            inputSchema = input,
            outputSchema = out.map(_.outputSchema),
            annotations = annotations(doc.hints),
          )
          ToolCall(t)((args, headers) => runBound(op, args, headers, out, err))

  def runBound[R, In, Err, Out](
      op: BoundOp[R, In, Err, Out],
      args: Json.Obj,
      headers: Headers,
      out: Option[Structured],
      err: Structured,
  ): ZIO[R, Nothing, CallToolResult] =
    OpArgs.request(op.endpoint.doc, args, headers) match
      case Left(e)    => ZIO.succeed(failed(e.message))
      case Right(req) =>
        op.input(req)
          .foldZIO(
            res => res.body.utf8.orElseSucceed(res.status.text).map(failed),
            in =>
              op.run(in)
                .fold(
                  e =>
                    op.endpoint.errors.json(e) match
                      case Some(raw) => typedFailure(raw, err)
                      case None      =>
                        val res = op.endpoint.encodeErr(e)
                        failed(res.body.text.getOrElse(res.status.text))
                  ,
                  o =>
                    encode(op, o) match
                      case Right(json) => success(json, out)
                      case Left(err)   => failed(err.message),
                ),
          )

  /** A typed value as a result: the text block carries the same JSON for a model that reads only text. */
  def success(value: Json, shape: Option[Structured]): CallToolResult =
    CallToolResult(Chunk(ContentBlock.Text(text(value))), shape.map(_.wrap(value)))

  /** An endpoint's own error: `isError`, with the error ADT's JSON in `structuredContent` for a typed caller. */
  def typedFailure(errorJson: String, shape: Structured): CallToolResult =
    errorJson.fromJson[Json] match
      case Right(json) =>
        CallToolResult(Chunk(ContentBlock.Text(errorJson)), Some(shape.wrap(json)), isError = Some(true))
      case Left(_) => failed(errorJson)

  def failed(message: String): CallToolResult =
    CallToolResult(Chunk(ContentBlock.Text(message)), isError = Some(true))

  private def text(value: Json): String =
    value match
      case Json.Str(s) => s
      case other       => other.toJson

  private def encode[R, In, Err, Out](op: BoundOp[R, In, Err, Out], out: Out): Either[HeddleError, Json] =
    op.endpoint.outputBody.filter(_.mediaType.isJson) match
      case Some(body) =>
        body.encode(out) match
          case Payload.Strict(bytes) =>
            BodyCodec.utf8(bytes).fromJson[Json].left.map(BodyError.Json(_))
          case Payload.Streamed(_, _) =>
            Left(BodyError.Json("a streamed body is not a tool result"))
      case None => Left(OpArgsError.NonJsonSuccess)

  private[server] def objectSchema(schema: Json, tool: String): Either[McpBuildError, Json.Obj] =
    schema match
      case o: Json.Obj if o.get("type").contains(Json.Str("object")) => Right(o)
      case _ => Left(McpBuildError.NotPromotable(tool, OpArgsError.NotAnObject))

  private def annotations(hints: List[Hint]): Option[ToolAnnotations] =
    if hints.isEmpty then None
    else
      val on = (h: Hint) => Option.when(hints.contains(h))(true)
      Some(
        ToolAnnotations(
          readOnlyHint = on(Hint.ReadOnly),
          destructiveHint = on(Hint.Destructive),
          idempotentHint = on(Hint.Idempotent),
          openWorldHint = on(Hint.OpenWorld),
        )
      )
end ToolCall
