package heddle.docs

import heddle.*
import heddle.docs.fixture.*
import heddle.mcp.{LiveCard, Mcp}
import heddle.mcp.apps.*
import heddle.mcp.client.McpClient
import heddle.mcp.apps.host.*
import heddle.mcp.protocol.{Implementation, ResourceContents, ToolName}
import specular.*
import specular.ziotest.DocSpecSuite
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

final case class StepNote(path: String) derives Schema, JsonCodec

object McpAppsPage extends DocSpecSuite:
  private val bill = Shed(UiUri("ui://box-office/bill"), "Tonight's bill", Grant.launch(BoxOffice.listShows))(
    (show = Grant.app(BoxOffice.getShow))
  )

  private val view = UiDocument("Tonight's bill", "document.getElementById('app').textContent = 'loading'")

  def doc = page("MCP Apps")(
    md"""
An MCP App attaches a view to a tool. The server serves the view's HTML as a `ui://` resource.
A host shows the tool's result in that view, inside a sandboxed iframe, and relays what the view
asks for over `postMessage`. Heddle's rule for all of it:

> The view is untrusted. The shed is typed. The host decides.

```mermaid
flowchart LR
  subgraph Server
    E[Endpoints] --> T[tools with _meta.ui]
    E --> R[ui:// view]
  end
  subgraph Host
    P[policy clamp] --> F[sandboxed iframe]
  end
  subgraph View
    V[Scala.js view] --> B[bridge]
  end
  R -- resources/read --> P
  B -- tools/call, gated --> T
```

The view never names a tool with a string. It picks a grant from its **shed**, and every grant is
one of the same `Endpoint`s the server binds.
""",
    section("The shed")(
      md"""
A shed is one view's grants and the policy it asks for. `Grant.launch` is the tool the model
calls to open the view. `Grant.app` tools are the ones only the view calls, and the host keeps
them from the model. The tools are a named tuple, so a view calls `_.show`, never `"get_show"`.
""",
      exampleValue(bill.grants.map(g => g.toolName -> g.visibility))
        .assert(gs => assertTrue(gs == List("list_shows" -> Visibility.ModelAndApp, "get_show" -> Visibility.App))),
      expectFail("""Shed(UiUri("ui://box-office/bill"), "Bill", Grant.launch(BoxOffice.listShows))((show = 42))""")
        .assert(errors => assertTrue(errors.exists(_.message.contains("must be a Grant")))),
      expectFail("""UiUri("https://box-office.example/bill")""")
        .assert(errors => assertTrue(errors.exists(_.message.contains("not a ui://")))),
    ),
    section("Serving a view")(
      md"""
`mcp.withApp(shed, document)` does the server's part:

- serves the document as the `ui://` resource, with MIME `text/html;profile=mcp-app`
- marks every granted tool with `_meta.ui` (the view's URI and who may call it)
- lists the view-only tools, which are not promoted to the model, with `visibility: ["app"]`
- advertises the MCP Apps extension

`UiDocument` renders the HTML from the view's linked Scala.js script, so the server knows the
script's CSP hash by construction and publishes it for a host to pin. Read back through
Heddle's own client, exactly as a host would:
""",
      exampleZIO {
        ZIO.scoped {
          for
            store <- BoxOffice.seed
            mcp   <- ZIO.fromEither(BoxOffice.mcpOf(store))
            app   <- ZIO.fromEither(mcp.withApp(bill, view))
            host  <- McpClient
              .http("http://box-office.test/mcp", McpClient.Settings(Implementation("docs", "1")))
              .provideSome[Scope](Client.inMemory(app.routes))
            tools    <- host.listTools
            contents <- host.readResource(bill.uri.value)
          yield
            val marked = tools.map(t => t.name.value -> UiMeta.decodeTool(t.meta)._1.visibility).toMap
            val html   = contents.collectFirst { case t: ResourceContents.Text => t.text }
            (marked, html.exists(_.contains("<div id=\"app\"></div>")))
        }
      }.assert { (marked, served) =>
        assertTrue(
          marked.get("list_shows").contains(Visibility.ModelAndApp),
          marked.get("get_show").contains(Visibility.App),
          served,
        )
      },
    ),
    section("What a view may ask for")(
      md"""
A view asks for a `UiPolicy`: which origins it reaches for each network directive, browser
permissions, a stable origin, and whether it wants a border. `UiPolicy.closed` is the default:
no network, no permissions, a fresh opaque origin. A host allows a `HostPolicy`, and the view
gets the ask **clamped** by the allowance. The clamp only takes away, and `narrowed` says what it
took so the host can log it:
""",
      exampleValue {
        val weather = Origin("https://api.weather.example")
        val tracker = Origin("https://tracker.example")
        val ask     = UiPolicy(Network(connect = Set(weather, tracker)), permissions = Set(Permission.Camera))
        val host    = HostPolicy(
          NetworkAllowance(Admit.Only(Set(weather)), Admit.none, Admit.none, Admit.none),
          permissions = Set.empty,
          stable = StableOrigins.Refuse,
        )
        val clamp = Clamp[UiPolicy, HostPolicy]
        (clamp.clamp(ask, host), clamp.narrowed(ask, host))
      }.assert { (granted, taken) =>
        assertTrue(
          granted.network.connect == Set(Origin("https://api.weather.example")),
          granted.permissions.isEmpty,
          taken.length == 2,
        )
      },
      md"""
The clamp's laws are checked over generated policies:

| Law | Meaning |
| --- | --- |
| Only narrows | The result never grants more than the ask |
| Idempotent | Clamping twice by one allowance is clamping once |
| Identity and zero | `HostPolicy.open` changes nothing; `HostPolicy.closed` leaves an isolated view |
| Monotone | A wider allowance never yields a narrower result |
| Honest audit | `narrowed` is empty exactly when nothing was taken |
""",
    ),
    section("Reading any server's _meta.ui")(
      md"""
A host reads `_meta.ui` from servers it does not control, so decoding is total and never
permissive. What it cannot trust, it drops and reports: a wildcard origin, a path, an unknown
permission, a bad `ui://` URI. It also reads the legacy `ui/resourceUri` key, as the spec asks.
""",
      exampleZIO {
        val meta =
          """{"ui":{"csp":{"connectDomains":["https://api.example.com","https://*.cdn.example.com"]},"permissions":{"camera":{},"teleport":{}}}}"""
        ZIO.fromEither(meta.fromJson[Json.Obj]).map(obj => UiMeta.decodeResource(Some(obj)))
      }.assert { (policy, problems) =>
        assertTrue(
          policy.network.connect == Set(Origin("https://api.example.com")),
          policy.permissions == Set(Permission.Camera),
          problems.length == 2,
        )
      },
    ),
    section("The view protocol")(
      md"""
A view and its host speak JSON-RPC over `postMessage`: the SEP-1865 `ui/*` methods plus MCP's
own `tools/call`, `resources/read`, and `ping`. Heddle models each direction as a closed enum,
so a message is a value, and one heddle does not know is a typed refusal:

| Enum | Direction | Messages |
| --- | --- | --- |
| `ViewRequest` | view to host | `Initialize`, `OpenLink`, `DownloadFile`, `SendMessage`, `RequestDisplayMode`, `UpdateModelContext`, `CallTool`, `ReadResource`, `Ping` |
| `ViewNotification` | view to host | `Initialized`, `SizeChanged`, `RequestTeardown`, `Log` |
| `HostNotification` | host to view | `ToolInput`, `ToolInputPartial`, `ToolResult`, `ToolCancelled`, `HostContextChanged` |
| `HostRequest` | host to view | `ResourceTeardown` |
| `SandboxMessage` | host and relay only | `ProxyReady`, `ResourceReady` |

Each encodes to a JSON-RPC `Message` and decodes back from one. A `ui/message` must come from the
user, a download may carry only resources, and a tool name must be a tool name; anything else is
`UiError.BadParams` naming the method and the reason.

The host context arrives whole in the `ui/initialize` result, then in parts: a
`host-context-changed` notification names only what changed, and `merge` applies it. The standard
theme variables are the typed `HostVar` enum, container sizes are an `Extent` per side (fixed,
bounded, or free), and fields a newer host sends that this revision does not know are kept in
`extra`.
""",
      exampleValue {
        val start = """{"theme":"light","displayMode":"inline","containerDimensions":{"width":400,"maxHeight":600}}"""
        val patch = """{"theme":"dark","styles":{"variables":{"--color-text-primary":"#fafafa"}}}"""
        for
          context <- start.fromJson[heddle.mcp.apps.ui.HostContext]
          change  <- patch.fromJson[heddle.mcp.apps.ui.HostContext]
        yield context.merge(change)
      }.assert { merged =>
        import heddle.mcp.apps.ui.*
        assertTrue(
          merged.map(_.theme) == Right(Some(Theme.Dark)),
          merged.map(_.displayMode) == Right(Some(DisplayMode.Inline)),
          merged.map(_.containerDimensions) == Right(Some(ContainerDimensions(Extent.AtMost(600), Extent.Fixed(400)))),
          merged.map(_.styles.map(_.variables)) == Right(Some(Map(HostVar.ColorTextPrimary -> "#fafafa"))),
        )
      },
      exampleValue {
        import heddle.mcp.apps.ui.*
        ViewRequest.decode("ui/message", Json.Obj("role" -> Json.Str("assistant"), "content" -> Json.Arr()))
      }.assert { refused =>
        assertTrue(refused.left.toOption.map(_.message).contains("ui/message: role must be user, not assistant"))
      },
    ),
    section("The view bridge")(
      md"""
A view connects to its host with `AppBridge.connect(shed, port, settings)`. The handshake is
`ui/initialize` and then `ui/notifications/initialized`; the bridge answers and routes messages
until its scope closes. `ViewPort` is the transport. In a browser it is
`PostMessageBridge.toParent`: the view posts to `window.parent` and hears only messages from it,
as the ext-apps SDK does, and anything that is not JSON-RPC is dropped. `ViewPort.pair` joins a
host and a view in one process, as the tests do. A host process that is not the page serves with
`RemoteFrame`: `Mount.serve` runs there, and the page's `Frame.follow` only frames and carries
`FrameEvent`s.

```scala
ZIO.scoped {
  for
    bridge <- AppBridge.connect(bill, PostMessageBridge.toParent, AppBridge.Settings(Implementation("bill-view", "1")))
    show   <- bridge.call(_.show)(7)          // Int in, Show out, ShowNotFound as a typed error
  yield show
}
```

A view calls only its shed's grants, by picking them, and each call reuses the MCP client's
typed path: the input becomes the tool's arguments, and the result comes back as the endpoint's
output or one of its declared errors (`McpCallFailure.Domain`).

The view renders the launch tool's lifecycle from `bridge.run`, a stream of `Run[In, Err, Out]`
whose types come from the shed's launch grant. The host's notifications step it: a partial input
the model is still writing (shown, never trusted), the call, and its result, cancellation, or a
payload the launch tool's types cannot read. The host context arrives with the handshake and
changes through `bridge.context`. When the host tears the view down, the bridge runs the view's
`onTeardown` before it answers.
""",
      exampleZIO {
        import heddle.mcp.apps.ui.*
        for
          called <- Run.step(BoxOffice.listShows)(Run.waiting, HostNotification.ToolInput(Json.Obj()))
          early  <- Run.step(BoxOffice.listShows)(
            Run.waiting,
            HostNotification.ToolResult(heddle.mcp.protocol.CallToolResult(Chunk.empty)),
          )
        yield (called, early)
      }.assert { (called, early) =>
        import heddle.mcp.apps.ui.*
        assertTrue(
          called == Run.Called(()),
          early == Run.Unreadable("a tool result arrived before its input"),
        )
      },
    ),
    section("The consent gate")(
      md"""
A view's `tools/call` stops at [[heddle.mcp.apps.host.ConsentGate]] before it reaches the server.
The iframe is not the answerer. [[heddle.mcp.apps.host.ConsentOutcome.AllowOnce]] covers that
call. [[heddle.mcp.apps.host.ConsentOutcome.AllowForSession]] lasts while the remembering layer
is open. [[heddle.mcp.apps.host.ConsentOutcome.AllowUntilRevoked]] lasts until
[[heddle.mcp.apps.host.ConsentGate.revoke]]. The key is the server, the view, the tool, and an
argument pattern. Allow-for-session and allow-until-revoked both store the pattern. A later call
is allowed only when its canonical arguments satisfy it. Approving with no pattern stores the
exact canonical arguments of that call. It never means any arguments.

The pattern is [[heddle.mcp.apps.host.GrantPattern.Exact]] or a conjunction of
[[heddle.mcp.apps.host.ArgMatcher]]s: `Eq`, `PathPrefix`, and `OneOf`. A path prefix is compared
as segments, so `/repo` does not cover `/repository`, and `..` is rejected rather than resolved.
There is no regular expression. Canonical form sorts object keys, keeps the first of a duplicated
key, and treats `1` and `1.0` as the same number. The reference host's consent dialog asks for the
pattern. Its select indexes the canonical fields.

[[heddle.mcp.apps.host.GrantStore]] `.memory` is the default, bounded to 256 live grants. Two
patterns for one server, view, and tool are two grants. Pass [[heddle.mcp.apps.host.GrantStore]]
`.file` when a restart must keep allow-until-revoked grants. The file is
`{"version":1,"grants":[...]}` and each grant carries its pattern. A missing version, and the old
JSON array, is [[heddle.mcp.apps.host.GrantStoreError.Legacy]]: those rows named no arguments, and
loading them would allow any call. Any other version is
[[heddle.mcp.apps.host.GrantStoreError.UnsupportedVersion]]. `session` rows are dropped on load,
because the scope that remembered them is gone. Over capacity, the newest until-revoked rows are
kept. The file store is JVM-only. JS fails that layer with
[[heddle.mcp.apps.host.GrantStoreError.Unavailable]]. A full store does not stick a new grant:
that call is still allowed, and the next one asks again. [[heddle.mcp.apps.host.ConsentGate.revoke]]
forgets every pattern for that server, view, and tool.

[[heddle.mcp.apps.host.ConsentMemory]] is the shared table. One dialog per frame still shares one
memory, and [[heddle.mcp.apps.host.RemoteFrame]] builds its gate from that service. Give it
`ConsentMemory.layer(GrantStore.file(path))` to persist allow-until-revoked grants.
""",
      exampleZIO {
        val request = ConsentRequest(ServerName("counter"), UiUri("ui://counter/view"), ToolName("inc"), Json.Obj())
        val other   = request.copy(arguments = Json.Obj("n" -> Json.Num(2)))
        for
          asks <- Ref.make(0)
          ask = (_: ConsentRequest) => asks.update(_ + 1).as(ConsentOutcome.AllowUntilRevoked)
          result <- (
            for
              gate   <- ZIO.service[ConsentGate]
              first  <- gate.decide(request)
              second <- gate.decide(request)
              third  <- gate.decide(other)
              _      <- gate.revoke(request.server, request.view, request.tool)
              fourth <- gate.decide(request)
              n      <- asks.get
            yield (first, second, third, fourth, n)
          ).provide(ConsentGate.remembering(ask))
        yield result
      }.assert { (first, second, third, fourth, n) =>
        assertTrue(
          first == ConsentOutcome.AllowUntilRevoked,
          second == ConsentOutcome.AllowUntilRevoked,
          third == ConsentOutcome.AllowUntilRevoked,
          fourth == ConsentOutcome.AllowUntilRevoked,
          n == 3,
        )
      },
      exampleValue {
        val raw =
          """{"version":1,"grants":[{"server":"counter","view":"ui://counter/view","tool":"inc","lifetime":"untilRevoked","pattern":{"type":"exact","arguments":{}}}]}"""
        val legacy  = """[{"server":"counter","view":"ui://counter/view","tool":"inc","lifetime":"untilRevoked"}]"""
        val decoded = GrantSnapshot.decode(raw)
        val round   = decoded.flatMap(rows => GrantSnapshot.decode(GrantSnapshot.encode(rows)))
        (
          round == decoded,
          decoded.exists(_.exists(_.lifetime == GrantLifetime.UntilRevoked)),
          GrantSnapshot.decode(legacy) == Left(GrantStoreError.Legacy),
          GrantSnapshot.decode("""{"version":2,"grants":[]}""") == Left(GrantStoreError.UnsupportedVersion(2)),
          GrantSnapshot
            .decode(raw.replace("untilRevoked", "session"))
            .exists(_.forall(_.lifetime == GrantLifetime.Session)),
        )
      }.assert { (round, durable, legacy, version, session) =>
        assertTrue(round, durable, legacy, version, session)
      },
    ),
    section("Step-up")(
      md"""
A mutating tool can declare [[heddle.mcp.approval.Approval.StepUp]]. Every call then needs a fresh
WebAuthn assertion. A stored grant does not replace the signature, and the ceremony does not write
an allow-until-revoked grant. Read-only tools are unchanged, and declaring step-up on one is a build
error. The watch page stays on the consent gate.

The server mints a challenge bound to the server name, the tool name, and the SHA-256 of the
canonical arguments, with a one-minute expiry. The challenge is single-use. A call with no
assertion returns `approval_required` in the tool result (`isError`, not a JSON-RPC error), along
with `challenge`, `expiresAt`, and `argsHash`. The next call sends `_meta."rocks.earlyeffect/stepUp"`
as `{challenge, assertion}`. A mismatch leaves the challenge open. A malformed value does not mint
a replacement. Replay, expiry, and an unknown challenge are their own result codes.

Verification is a [[heddle.mcp.approval.WebAuthnVerifier]] service.
[[heddle.mcp.approval.WebAuthnVerifier.notConfigured]] stays the default and refuses every
assertion after the challenge is spent. `Passkeys.verifier` replaces it when `heddle-oauth` is on
the classpath and checks an ES256 assertion. The reference host does not collect an assertion. An
external client completes the ceremony on `tools/call`.
""",
      exampleZIO {
        import heddle.mcp.approval.*
        import heddle.mcp.protocol.{CallToolResult, ClientRequest, Message, RequestId}
        val built = Mcp
          .from(Api("notes", "1"))
          .flatMap(_.tool[StepNote]("write", "Write a note").stepUp(note => ZIO.succeed(note.path)))
        val msg = Message
          .stateless(RequestId.Num(1), ClientRequest.CallTool(ToolName("write"), Json.Obj("path" -> Json.Str("/repo"))))
          .json
        ZIO
          .fromEither(built)
          .flatMap { mcp =>
            mcp.handle(msg).flatMap {
              case Some(body: Json.Obj) =>
                body.get("result") match
                  case Some(obj: Json.Obj) => ZIO.fromEither(obj.toJson.fromJson[CallToolResult])
                  case _                   => ZIO.fail("no result")
              case _ => ZIO.fail("no answer")
            }
          }
          .provide(ChallengeStore.memory, WebAuthnVerifier.notConfigured)
      }.assert { result =>
        import heddle.mcp.approval.StepUp
        val error = result.structuredContent.flatMap(_.get("error")).collect { case Json.Str(value) => value }
        assertTrue(result.failed, error.contains(StepUp.ApprovalRequired))
      },
    ),
    section("A live card")(
      md"""
A view that should move while it is open is a resource plus a stream. [[heddle.mcp.LiveCard]] writes
each element into the resource and calls [[heddle.mcp.Mcp.resourceUpdated]]. The view reads the body
with `resources/read`. Nothing polls, and session facts are not sent as `host-context-changed`.

The host forwards `notifications/resources/updated` only when `serverResources.subscribe` is set.
That flag remains experimental. A resource's author must grant access explicitly. The server checks each read,
subscribe, and unsubscribe against the current request and authenticated owner. Bind the session owner to the
verified principal your HTTP gate supplies, and publish owner-specific updates with that owner. For a shared URI,
use a request-aware reader backed by per-owner storage. Each session then reads and receives updates for its own owner.
`LiveCard.text` holds one shared body; use it for a public resource or one owner's resource. Resource list metadata remains public.

A subscription can acquire resources with `ZIO.acquireRelease`. Explicit unsubscribe, DELETE, and the last GET
listener disconnecting close its scope. Reconnecting keeps the owner-bound session and requires a fresh subscribe.
Each stdio connection has its own session and releases its subscriptions when it ends. A denied unsubscribe cannot
prevent disconnect cleanup. Subscription admission lasts until release; arrange explicit revocation when permissions
change.

`follow` runs in the caller's scope. Fork an unending producer stream in the server scope so it is interrupted with
the server. Closing a view releases its subscription resources independently of that shared producer.
""",
      exampleZIO {
        import heddle.mcp.protocol.{ClientRequest, Message, RequestId, Resource}
        import zio.stream.ZStream
        val page = Resource("ui://board/bill", "bill", mimeType = Some("text/html"))
        for
          body <- Ref.make("loading")
          mcp  <- ZIO.fromEither(Mcp.from(Api("notes", "1")).flatMap(_.withResources(LiveCard.text(page, body).public)))
          _    <- LiveCard.follow(mcp, page.uri, body, ZStream(1, 2))(n => s"<p>$n</p>")
          text <- body.get
          raw  <- mcp.handle(Message.stateless(RequestId.Num(1), ClientRequest.ReadResource(page.uri)).json)
        yield (text, raw.fold("")(_.toJson))
      }.assert { (text, raw) =>
        assertTrue(text == "<p>2</p>", raw.contains("<p>2</p>"), !raw.contains("host-context-changed"))
      },
    ),
  )
end McpAppsPage
