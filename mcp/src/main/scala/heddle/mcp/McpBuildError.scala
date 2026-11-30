package heddle.mcp

import heddle.endpoint.OpArgsError
import heddle.error.HeddleError
import heddle.mcp.protocol.{EventName, ToolName, ToolNameError}

/** Why `Mcp.from` or `withResources` refused. Found before the server starts, so a bad tool never reaches a client. */
enum McpBuildError(val message: String) extends HeddleError:
  case InvalidToolName(operation: String, reason: ToolNameError)
      extends McpBuildError(s"$operation: ${reason.message}. Rename it with .mcp(\"a_valid_name\").")
  case NotPromotable(tool: String, reason: OpArgsError)
      extends McpBuildError(s"$tool cannot be an MCP tool: ${reason.message}")
  case DuplicateTool(name: ToolName)   extends McpBuildError(s"two tools are named ${name.value}")
  case DuplicateResource(uri: String)  extends McpBuildError(s"two resources have the uri $uri")
  case NoSuchTool(name: ToolName)      extends McpBuildError(s"no operation is named ${name.value}")
  case ReadOnlyStepUp(name: ToolName)  extends McpBuildError(s"${name.value} is read-only, so it takes no step-up")
  case DuplicateEvent(name: EventName) extends McpBuildError(s"two events are named ${name.value}")
  case BadReplay                    extends McpBuildError("a replay window needs at least one event and a positive age")
  case EventSchema(name: EventName) extends McpBuildError(s"${name.value} needs an object schema")
