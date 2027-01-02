use serde::{Deserialize, Serialize};

/// Per-thread execution policy governing tool and filesystem approvals.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum PermissionMode {
    /// Prompt on all file writes, shell commands, and network actions.
    #[serde(alias = "supervised")]
    Ask,
    /// Auto-approve workspace file edits, prompt on shell/network actions.
    #[serde(alias = "accept-edits")]
    Workspace,
    /// Evaluate permissions via live symbolic Datalog & Scheme rules.
    #[serde(alias = "symbolic-policy")]
    Symbolic,
    /// Auto-approve all workspace tools and commands.
    #[serde(alias = "full-auto")]
    Auto,
    /// Strictly read-only: deny all writes and mutating shell commands.
    ReadOnly,
}

impl PermissionMode {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Ask => "ask",
            Self::Workspace => "workspace",
            Self::Symbolic => "symbolic",
            Self::Auto => "auto",
            Self::ReadOnly => "read-only",
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Self::Ask => "Supervised",
            Self::Workspace => "Accept Edits",
            Self::Symbolic => "Symbolic Policy",
            Self::Auto => "Full Auto",
            Self::ReadOnly => "Read Only",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "ask" | "supervised" => Some(Self::Ask),
            "workspace" | "accept-edits" | "accept_edits" => Some(Self::Workspace),
            "symbolic" | "symbolic-policy" | "symbolic_policy" => Some(Self::Symbolic),
            "auto" | "full-auto" | "full_auto" => Some(Self::Auto),
            "read-only" | "readonly" => Some(Self::ReadOnly),
            _ => None,
        }
    }

    pub fn all() -> [Self; 5] {
        [
            Self::Ask,
            Self::Workspace,
            Self::Symbolic,
            Self::Auto,
            Self::ReadOnly,
        ]
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum PolicyVerdict {
    Allow,
    Deny,
    Prompt,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PolicyDecision {
    pub verdict: PolicyVerdict,
    pub reason: String,
    pub matched_rule: Option<String>,
}
