use trimarun_protocol::{HarnessId, QuotaState, ThreadStatus, ToolStatus};

pub fn harness_badge(id: HarnessId) -> &'static str {
    match id {
        HarnessId::Claude => "CL",
        HarnessId::Codex => "CX",
        HarnessId::Agy => "AG",
    }
}

pub fn status_dot(status: ThreadStatus) -> &'static str {
    match status {
        ThreadStatus::Running => "●",
        ThreadStatus::WaitingApproval => "◆",
        ThreadStatus::Error => "▲",
        ThreadStatus::Idle => "○",
    }
}

pub fn tool_glyph(status: ToolStatus) -> &'static str {
    match status {
        ToolStatus::Running => "◌",
        ToolStatus::Completed => "✓",
        ToolStatus::Failed => "✗",
        ToolStatus::Declined => "⊘",
    }
}

pub fn quota_glyph(state: QuotaState) -> &'static str {
    match state {
        QuotaState::Healthy => "●",
        QuotaState::Throttled => "◐",
        QuotaState::Exhausted => "○",
    }
}
