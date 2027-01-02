use serde::{Deserialize, Serialize};

use super::vcs::GitFileStatus;

/// Four diff inspection scopes for precise review of agent and branch changes.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum DiffScope {
    /// Exact files and hunks modified during the most recent agent turn.
    LatestTurn,
    /// Working tree and index changes (default).
    #[default]
    Uncommitted,
    /// Inspect a specific commit SHA on the branch.
    Commit(String),
    /// Full feature-branch diff against the repository's base branch (`main`/`origin/main`).
    AgainstBase,
}

impl DiffScope {
    pub fn label(&self) -> String {
        match self {
            Self::LatestTurn => "Latest Turn".to_string(),
            Self::Uncommitted => "Uncommitted".to_string(),
            Self::Commit(sha) => format!("Commit {}", &sha[..sha.len().min(7)]),
            Self::AgainstBase => "vs Base".to_string(),
        }
    }

    pub fn parse(raw: &str) -> Option<Self> {
        let trimmed = raw.trim();
        let lower = trimmed.to_ascii_lowercase();
        if lower == "latest" || lower == "latest-turn" || lower == "latest_turn" {
            return Some(Self::LatestTurn);
        }
        if lower == "uncommitted" || lower == "working" {
            return Some(Self::Uncommitted);
        }
        if lower == "base" || lower == "against-base" || lower == "against_base" {
            return Some(Self::AgainstBase);
        }
        if let Some(sha) = trimmed.strip_prefix("commit:")
            && !sha.trim().is_empty()
        {
            return Some(Self::Commit(sha.trim().to_string()));
        }
        None
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DiffResult {
    #[serde(default)]
    pub scope: DiffScope,
    pub patch: String,
    pub staged_patch: String,
    pub files: Vec<GitFileStatus>,
    #[serde(default)]
    pub base_ref: Option<String>,
    #[serde(default)]
    pub commit_sha: Option<String>,
}
