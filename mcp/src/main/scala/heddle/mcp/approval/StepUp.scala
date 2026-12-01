package heddle.mcp.approval

import heddle.http.header.Headers
import heddle.mcp.protocol.{CallToolResult, CanonicalArgs, ContentBlock, Tool}
import heddle.mcp.server.ToolCall
import zio.json.ast.Json
import zio.{Chunk, Duration, ZIO}
import zio.durationInt

/** The server side of [[Approval.StepUp]]. A call with no assertion is `approval_required` and mints a challenge bound
  * to this server, this tool, and the canonical arguments. The next call presents that challenge once. A stored grant
  * is not consulted, and a successful check does not write one: this effect's environment is the challenge store and
  * the verifier.
  *
  * The assertion rides on `tools/call` `_meta` under [[MetaKey]], as `{"challenge", "assertion"}`. A present value that
  * is not that object is [[Malformed]] and does not mint a replacement. Read-only tools are returned unchanged.
  *
  * {{{
  * mcp.requireStepUp(ToolName("add_note"))
  * }}}
  */
object StepUp:
  type Env = ChallengeStore & WebAuthnVerifier

  /** `tools/call` `_meta` key carrying `{challenge, assertion}`. */
  val MetaKey = "rocks.earlyeffect/stepUp"

  /** Tool `_meta` key set when [[Approval.StepUp]] is declared. The value is [[Mark]]. */
  val ApprovalKey = "rocks.earlyeffect/approval"

  val Mark: String = "step-up"

  val Ttl: Duration = 60.seconds

  val ApprovalRequired  = "approval_required"
  val NotConfigured     = "step_up_not_configured"
  val Expired           = "step_up_expired"
  val Replay            = "step_up_replay"
  val Unknown           = "step_up_unknown"
  val Mismatch          = "step_up_mismatch"
  val Invalid           = "step_up_invalid"
  val Malformed         = "step_up_malformed"
  val Unavailable       = "step_up_unavailable"
  val BadSignature      = "step_up_bad_signature"
  val Origin            = "step_up_origin"
  val RpId              = "step_up_rp_id"
  val UserPresent       = "step_up_user_present"
  val UserVerified      = "step_up_user_verified"
  val Counter           = "step_up_counter"
  val UnknownCredential = "step_up_unknown_credential"
  val Challenge         = "step_up_challenge"

  def armed(tool: Tool): Boolean =
    tool.meta.flatMap(_.get(ApprovalKey)).contains(Json.Str(Mark))

  def readOnly(tool: Tool): Boolean =
    tool.annotations.flatMap(_.readOnlyHint).contains(true)

  /** The tool, or the same tool when it is read-only or already stepped up. The wrapped call canonicalizes arguments
    * before it binds the challenge and before it runs the tool, so a duplicated key cannot approve one value and
    * execute another.
    */
  def guard[R](server: String, inner: ToolCall[R]): ToolCall[R & Env] =
    if readOnly(inner.tool) || armed(inner.tool) then inner
    else
      val base   = inner.tool.meta.getOrElse(Json.Obj())
      val kept   = base.fields.filterNot(_._1 == ApprovalKey)
      val marked = inner.tool.copy(meta = Some(Json.Obj(kept :+ (ApprovalKey -> Json.Str(Mark)))))
      new ToolCall[R & Env]:
        val tool: Tool                                                                    = marked
        def call(args: Json.Obj, headers: Headers): ZIO[R & Env, Nothing, CallToolResult] =
          call(args, headers, Json.Obj())

        override def call(args: Json.Obj, headers: Headers, meta: Json.Obj): ZIO[R & Env, Nothing, CallToolResult] =
          val canonical = CanonicalArgs.obj(args)
          val hash      = CanonicalArgs.hash(canonical)
          val binding   = ChallengeBinding(server, inner.tool.name.value, hash)
          presented(meta) match
            case Presented.Malformed => ZIO.succeed(refusal(Malformed))
            case Presented.Absent    =>
              ZIO
                .serviceWithZIO[ChallengeStore](_.issue(binding, Ttl))
                .fold(
                  fault => refusal(issueCode(fault)),
                  row =>
                    refusal(
                      ApprovalRequired,
                      "challenge" -> Json.Str(row.challenge),
                      "expiresAt" -> Json.Num(row.expiresAt),
                      "argsHash"  -> Json.Str(hash),
                    ),
                )
            case Presented.Assertion(challenge, assertion) =>
              ZIO
                .serviceWithZIO[ChallengeStore](_.take(challenge, binding))
                .foldZIO(
                  fault => ZIO.succeed(refusal(takeCode(fault))),
                  _ =>
                    ZIO
                      .serviceWithZIO[WebAuthnVerifier](_.verify(challenge, assertion))
                      .foldZIO(
                        fault => ZIO.succeed(refusal(verifyCode(fault))),
                        _ => inner.call(canonical, headers, meta),
                      ),
                )
      end new
  end guard

  private enum Presented:
    case Absent
    case Malformed
    case Assertion(challenge: String, assertion: Json)

  private def presented(meta: Json.Obj): Presented =
    meta.get(MetaKey) match
      case None                => Presented.Absent
      case Some(obj: Json.Obj) =>
        (obj.get("challenge"), obj.get("assertion")) match
          case (Some(Json.Str(challenge)), Some(assertion)) if challenge.nonEmpty =>
            Presented.Assertion(challenge, assertion)
          case _ => Presented.Malformed
      case Some(_) => Presented.Malformed

  private def refusal(code: String, extra: (String, Json)*): CallToolResult =
    CallToolResult(
      Chunk(ContentBlock.Text(code)),
      Some(Json.Obj(Chunk("error" -> Json.Str(code)) ++ Chunk.fromIterable(extra))),
      Some(true),
    )

  private def issueCode(fault: ChallengeFault): String = fault match
    case ChallengeFault.Unavailable => Unavailable
    case ChallengeFault.Unknown     => Unknown
    case ChallengeFault.Expired     => Expired
    case ChallengeFault.Replay      => Replay
    case ChallengeFault.Mismatch    => Mismatch

  private def takeCode(fault: ChallengeFault): String = issueCode(fault)

  private def verifyCode(fault: WebAuthnFault): String = fault match
    case WebAuthnFault.NotConfigured     => NotConfigured
    case WebAuthnFault.Invalid           => Invalid
    case WebAuthnFault.Challenge         => Challenge
    case WebAuthnFault.Origin            => Origin
    case WebAuthnFault.RpId              => RpId
    case WebAuthnFault.UserPresent       => UserPresent
    case WebAuthnFault.UserVerified      => UserVerified
    case WebAuthnFault.UnknownCredential => UnknownCredential
    case WebAuthnFault.BadSignature      => BadSignature
    case WebAuthnFault.Counter           => Counter
end StepUp
