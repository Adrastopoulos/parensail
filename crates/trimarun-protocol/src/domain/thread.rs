use serde::{Deserialize, Serialize};

use super::approval::ApprovalRequest;
use super::handoff::HandoffPacket;
use super::policy::PermissionMode;
use super::quota::QuotaHealth;
use super::session::NativeSession;
use super::turn::{AsideEntry, ContextUsage, Message, PendingInput, TokenUsage, ToolCall};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum HarnessId {
    Claude,
    Codex,
    Agy,
}

impl HarnessId {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Claude => "claude",
            Self::Codex => "codex",
            Self::Agy => "agy",
        }
    }

    pub fn title(self) -> &'static str {
        match self {
            Self::Claude => "Claude Code",
            Self::Codex => "Codex",
            Self::Agy => "Antigravity",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "claude" | "claude-code" => Some(Self::Claude),
            "codex" => Some(Self::Codex),
            "agy" | "antigravity" | "acp" => Some(Self::Agy),
            _ => None,
        }
    }

    pub fn all() -> [Self; 3] {
        [Self::Claude, Self::Codex, Self::Agy]
    }
}

impl std::fmt::Display for HarnessId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum EffortLevel {
    Low,
    Medium,
    High,
    XHigh,
    Max,
}

impl EffortLevel {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Low => "low",
            Self::Medium => "medium",
            Self::High => "high",
            Self::XHigh => "xhigh",
            Self::Max => "max",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "low" => Some(Self::Low),
            "medium" => Some(Self::Medium),
            "high" => Some(Self::High),
            "xhigh" => Some(Self::XHigh),
            "max" => Some(Self::Max),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ThreadStatus {
    Idle,
    Running,
    WaitingApproval,
    Error,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Thread {
    pub id: String,
    pub project_id: String,
    pub title: String,
    pub cwd: String,
    pub worktree_path: Option<String>,
    pub branch: Option<String>,
    pub harness: HarnessId,
    pub model: String,
    pub effort: Option<EffortLevel>,
    pub mode: PermissionMode,
    pub status: ThreadStatus,
    pub active_turn_id: Option<String>,
    pub interrupted: bool,
    pub usage: TokenUsage,
    pub context: Option<ContextUsage>,
    pub created_at: i64,
    pub updated_at: i64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct HarnessInfo {
    pub id: HarnessId,
    pub title: String,
    pub installed: bool,
    pub executable: Option<String>,
    pub version: Option<String>,
    pub base_url: Option<String>,
    pub default_model: String,
    pub models: Vec<String>,
    pub efforts: Vec<EffortLevel>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DaemonStatus {
    pub version: String,
    pub pid: u32,
    pub socket_path: String,
    pub harnesses: Vec<HarnessInfo>,
    pub project_count: usize,
    pub thread_count: usize,
    pub active_turns: usize,
    #[serde(default)]
    pub mobile_enabled: bool,
    #[serde(default)]
    pub mobile_origin: Option<String>,
    #[serde(default)]
    pub mcp_url: Option<String>,
    #[serde(default)]
    pub symbolic_generation: u64,
    #[serde(default)]
    pub plugin_count: usize,
    #[serde(default)]
    pub quotas: Vec<QuotaHealth>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ThreadSnapshot {
    pub thread: Thread,
    pub messages: Vec<Message>,
    pub tool_calls: Vec<ToolCall>,
    pub approvals: Vec<ApprovalRequest>,
    pub pending_inputs: Vec<PendingInput>,
    pub asides: Vec<AsideEntry>,
    pub native_sessions: Vec<NativeSession>,
    pub latest_handoff: Option<HandoffPacket>,
}
