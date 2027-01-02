use std::path::Path;

use anyhow::{Result, anyhow};
use trimarun_protocol::{CommitResult, EffortLevel, HarnessId};

use super::branch_guard::check_protected_branch;
use super::staging::stage_files;
use super::{current_branch, run_git};

#[derive(Debug, Clone)]
pub struct AttributionMeta {
    pub harness: HarnessId,
    pub model: String,
    pub effort: Option<EffortLevel>,
    pub session_id: Option<String>,
}

pub fn format_commit_message(message: &str, attribution: Option<&AttributionMeta>) -> String {
    let trimmed = message.trim();
    let Some(attr) = attribution else {
        return trimmed.to_string();
    };
    let mut trailers = vec![
        format!("AI-Agent: {}", attr.harness.as_str()),
        format!("AI-Model: {}", attr.model),
    ];
    if let Some(effort) = attr.effort {
        trailers.push(format!("AI-Effort: {}", effort.as_str()));
    }
    if let Some(sid) = &attr.session_id {
        trailers.push(format!("AI-Session-Id: {sid}"));
    }
    format!("{trimmed}\n\n{}", trailers.join("\n"))
}

pub async fn commit_changes(
    cwd: &Path,
    message: &str,
    paths: Option<&[String]>,
    attribution: Option<&AttributionMeta>,
    allow_protected: bool,
) -> Result<CommitResult> {
    if message.trim().is_empty() {
        return Err(anyhow!("commit message cannot be empty"));
    }
    if !allow_protected {
        let guard = check_protected_branch(cwd).await;
        if guard.is_protected {
            let b = guard.branch.as_deref().unwrap_or("main");
            let sug = guard
                .suggested_worktree_branch
                .as_deref()
                .unwrap_or("feat/worktree");
            return Err(anyhow!(
                "protected branch `{b}` is locked against direct commits; spin up worktree `{sug}` or pass allow_protected"
            ));
        }
    }
    if let Some(ps) = paths.filter(|p| !p.is_empty()) {
        stage_files(cwd, Some(ps)).await?;
    }
    let full_message = format_commit_message(message, attribution);
    let (code, stdout, stderr) = run_git(cwd, &["commit", "-m", &full_message], None).await?;
    if code != 0 {
        let detail = if !stderr.trim().is_empty() {
            stderr.trim()
        } else {
            stdout.trim()
        };
        return Err(anyhow!("git commit failed: {detail}"));
    }
    let (_, sha_out, _) = run_git(cwd, &["rev-parse", "--short", "HEAD"], None).await?;
    Ok(CommitResult {
        sha: sha_out.trim().to_string(),
        branch: current_branch(cwd).await,
    })
}
