package heddle.mcp.approval

/** What a mutating tool requires beyond being listed. */
enum Approval:

  /** Every call needs a fresh WebAuthn assertion. A stored grant does not replace one, and the ceremony does not write
    * a grant.
    */
  case StepUp
end Approval
