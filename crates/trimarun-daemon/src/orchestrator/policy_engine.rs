use trimarun_protocol::{ApprovalKind, HarnessId, PermissionMode, PolicyDecision, PolicyVerdict};
use trimarun_symbolic::SymbolicRuntime;

/// Evaluates granular per-thread execution policies before prompting the user.
pub fn evaluate_tool_policy(
    mode: PermissionMode,
    harness: HarnessId,
    kind: ApprovalKind,
    tool_name: &str,
    detail: &str,
    symbolic: &SymbolicRuntime,
) -> PolicyDecision {
    match mode {
        PermissionMode::ReadOnly => PolicyDecision {
            verdict: PolicyVerdict::Deny,
            reason: "Thread is in ReadOnly mode".to_string(),
            matched_rule: Some("mode:read-only".to_string()),
        },
        PermissionMode::Auto => PolicyDecision {
            verdict: PolicyVerdict::Allow,
            reason: "Thread is in FullAuto mode".to_string(),
            matched_rule: Some("mode:full-auto".to_string()),
        },
        PermissionMode::Ask => PolicyDecision {
            verdict: PolicyVerdict::Prompt,
            reason: "Supervised mode prompts on all mutating actions".to_string(),
            matched_rule: Some("mode:supervised".to_string()),
        },
        PermissionMode::Workspace => {
            if kind == ApprovalKind::File {
                PolicyDecision {
                    verdict: PolicyVerdict::Allow,
                    reason: "AcceptEdits mode auto-approves workspace file edits".to_string(),
                    matched_rule: Some("mode:accept-edits".to_string()),
                }
            } else {
                PolicyDecision {
                    verdict: PolicyVerdict::Prompt,
                    reason: "AcceptEdits mode prompts on shell and network commands".to_string(),
                    matched_rule: Some("mode:accept-edits".to_string()),
                }
            }
        }
        PermissionMode::Symbolic => symbolic
            .evaluate_permission(harness.as_str(), tool_name, detail)
            .unwrap_or_else(|_| PolicyDecision {
                verdict: PolicyVerdict::Prompt,
                reason: "Symbolic runtime unavailable; falling back to prompt".to_string(),
                matched_rule: None,
            }),
    }
}
