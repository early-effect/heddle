# Resource subscription authorization and lifetime

## Contracts

Resource reads, subscription acquisition, and explicit unsubscribe run a request-aware authorization gate. The resource policy starts closed. Applications explicitly grant public access or use their authenticated request service through `Routes.provided`.

An HTTP session retains the authenticated owner that initialized it. Every subsequent GET, POST, and DELETE checks that owner before inspecting or mutating the session. Stdio resolves the configured owner once in its connection's supplied service environment before opening a unique session. Resource updates carry an explicit audience so an owner-specific update reaches only that owner's subscribed sessions.

Each subscription owns a child scope. Explicit unsubscribe, session deletion, the last GET listener disconnecting, and stdio connection termination close those scopes. Duplicate subscribe is idempotent. Failed acquisition leaves no subscription or retained finalizer. A reconnect starts with no subscriptions from a disconnected listener.

Pending acquisitions are reserved atomically and run outside the session state lock. A generation check prevents a completed acquisition from registering after disconnect or session close. Cancellation follows ZIO interruption masks: a masked acquisition remains supervised until it finishes, and its late finalizers encounter the already-closed scope. Owner validation also covers current-protocol POSTs carrying a session header and cancellation notifications. Resource list metadata remains public; content gates do not hide names. Subscription admission lasts until release, and applications remain responsible for revocation of previously granted access.

The existing layer graph remains: authenticated principal middleware via `Routes.provided`, MCP routes and resource policy, then session lease management. With authenticated ownership configured, a missing identity is a refusal. Unauthenticated sessions retain session-id-capability semantics.

## Verification

The pre-change deterministic `ResourceSessionSpec` reproduced stale subscriptions after disconnect: a listener attached after the original scope closed received `notifications/resources/updated` for the old subscription.

`HISTOS_HOME=/Users/russ/.histos CI=true ./histos test` exited 0: 2,570 tests passed across JVM, Scala.js, and the shared Native aggregate. The CLI reported 23 successful module/platform cells and zero failures. The assembled `zio-architect` review passed, and the repository scalafmt check reported zero unformatted files.

Focused resource and transport tests use queues, promises, and scopes. The actual socket-reset proof uses the suite's live clock, awaits stream and lease finalizers before server teardown, and asserts reconnect behavior through an ordered notification sentinel. It contains no sleeps or elapsed-time assertion.

## Audit ledger

| Category | Hit | Owning step | Status |
| --- | --- | --- | --- |
| Request identity | `Engine.read` drops request headers and session context | Resource gates | [x] |
| Authorization | Resource membership accepts every known URI | Resource gates | [x] |
| Builder identity | Every builder must preserve the configured owner extractor, including event declarations and principal wiring | Session ownership | [x] |
| Owner binding | HTTP GET, POST, and DELETE trust a session id without an owner check | Session ownership | [x] |
| Notification isolation | `resourceUpdated` broadcasts a URI across owners | Update audience | [x] |
| Resource lifetime | URI membership survives listener disconnect | Scoped subscriptions | [x] |
| Pending acquisition | Closing a supplied scope alone leaves the acquiring fiber running | Cancellation-safe leases | [x] |
| Cleanup atomicity | Removing a session must remain uninterruptible through shutdown | Cancellation-safe leases | [x] |
| Notification ordering | A stale snapshot can enqueue after unsubscribe finishes | Session publication barrier | [x] |
| Idle transport | An idle GET with no future writes cannot detect a dead peer | Periodic heartbeat and socket proof | [x] |
| Connection lifetime | Stdio uses one fixed session id and leaves it open | Scoped connections | [x] |
| Pipe ownership | Stdio must resolve the configured owner before opening its connection session | Scoped connections | [x] |
| Pipe failure | A failed notification or result write must terminate the connection scope | Scoped connections | [x] |
| API shape | Membership uses a Boolean operation selector | Resource operation enum | [x] |
| Policy shape | Public/private notification audience must agree with the installed access policy | Resource policy ADT | [x] |
| Lifecycle shape | Session open/closed states must use an exhaustive ADT | Session lifecycle ADT | [x] |
| Tests | Existing resource notification tests poll with live sleeps | Deterministic subscription tests | [x] |
| Existing totality debt | `McpSpec` catches `Throwable` in its pre-existing protected-route fixture | Outside this feature | [x] Recorded follow-up |

## Recorded follow-up concerns

| Category | Hit | Owner |
| --- | --- | --- |
| Runtime ownership | The immutable `Mcp` facade still owns server-wide session metadata; global eviction and a separate scoped runtime are broader lifecycle work | Deferred runtime lifecycle pass |
| Admission lifetime | An established subscription keeps its grant until release; per-delivery revocation and credential-expiry enforcement need a separate policy | Deferred revocation pass |
| Stateless cancellation | Truly stateless calls share a request-id cancellation namespace | Deferred stateless request isolation pass |
| Backpressure | Listener queues have no explicit capacity or slow-consumer policy | Deferred backpressure pass |
| Platform duplication | The existing concurrent-map adapter is duplicated across JVM and Native | Deferred adapter consolidation pass |
| Existing totality debt | Request notification context initializes a `FiberRef` with `Unsafe` in `Session.scala` | Deferred request-context pass |
| Existing event API | Event authorization uses Boolean decisions and its `Principal` constructor accepts unchecked text | Deferred Events API pass |

The existing `McpSpec` warning is recorded separately from the resource subscription contracts. No dependency addition or build-graph change is planned. These follow-up concerns carry no new guarantees in this change.

## Completion gates

- [x] Deterministic authorization, ownership, acquisition-race, and disconnect tests pass.
- [x] A real idle GET socket reset releases the listener and resource lease before server teardown, without a resource update.
- [x] Specular examples compile and their assertions pass.
- [x] Scalafmt and the assembled architecture review pass.
- [x] The exact full-suite command exits successfully.

Local delivery follows verification: create the authorized local commit, verify its author and committer with `git log -1`, then run `HISTOS_HOME=/Users/russ/.histos ./histos publish local`. The delivery report records the commit and exact published snapshot version.
