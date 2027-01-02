use std::path::Path;

use trimarun_protocol::BranchGuardStatus;
use uuid::Uuid;

use super::{current_branch, is_git_repo};

const PROTECTED_BRANCHES: &[&str] = &["main", "master", "production", "release"];

pub fn is_protected_branch_name(branch: &str) -> bool {
    let trimmed = branch.trim();
    PROTECTED_BRANCHES
        .iter()
        .any(|p| p.eq_ignore_ascii_case(trimmed))
}

pub async fn check_protected_branch(cwd: &Path) -> BranchGuardStatus {
    if !is_git_repo(cwd).await {
        return BranchGuardStatus {
            branch: None,
            is_protected: false,
            reason: None,
            suggested_worktree_branch: None,
        };
    }
    let branch = current_branch(cwd).await;
    let is_protected = branch.as_deref().is_some_and(is_protected_branch_name);
    if is_protected {
        let short = &Uuid::new_v4().to_string()[..8];
        BranchGuardStatus {
            branch: branch.clone(),
            is_protected: true,
            reason: Some(format!(
                "Direct commits and pushes to `{}` are guarded. Spin up an isolated worktree branch instead.",
                branch.as_deref().unwrap_or("main")
            )),
            suggested_worktree_branch: Some(format!("feat/wt-{short}")),
        }
    } else {
        BranchGuardStatus {
            branch,
            is_protected: false,
            reason: None,
            suggested_worktree_branch: None,
        }
    }
}
