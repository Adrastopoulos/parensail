pub mod branch_guard;
pub mod commit_writer;
pub mod diff_parser;
pub mod diff_scopes;
pub mod pr_client;
pub mod staging;
pub mod worktree_manager;

use std::path::Path;
use std::process::Stdio;

use anyhow::Result;
use tokio::io::AsyncWriteExt;
use tokio::process::Command;
use trimarun_protocol::{GitFileStatus, GitStatusSnapshot};

pub use branch_guard::{check_protected_branch, is_protected_branch_name};
pub use commit_writer::{AttributionMeta, commit_changes, format_commit_message};
pub use diff_parser::{
    ParsedDiffFile, ParsedDiffKind, ParsedDiffLine, extract_changed_paths, parse_unified_diff,
};
pub use diff_scopes::{git_diff, git_diff_scoped, git_log, snapshot_uncommitted_patch};
pub use pr_client::{git_create_pr, git_pr_status};
pub use staging::{apply_patch, revert_file, stage_files, unstage_files};
pub use worktree_manager::{create_worktree, list_worktrees, remove_worktree};

const SAFE_GIT_FLAGS: &[&str] = &[
    "--no-pager",
    "-c",
    "core.fsmonitor=false",
    "-c",
    "safe.bareRepository=explicit",
];

pub(crate) async fn run_git(
    cwd: &Path,
    args: &[&str],
    stdin_bytes: Option<&[u8]>,
) -> Result<(i32, String, String)> {
    let mut cmd = Command::new("git");
    cmd.args(SAFE_GIT_FLAGS)
        .args(args)
        .current_dir(cwd)
        .env("GIT_TERMINAL_PROMPT", "0")
        .env("GIT_OPTIONAL_LOCKS", "0")
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());

    if stdin_bytes.is_some() {
        cmd.stdin(Stdio::piped());
    } else {
        cmd.stdin(Stdio::null());
    }

    let mut child = cmd.spawn()?;
    if let Some(bytes) = stdin_bytes
        && let Some(mut stdin) = child.stdin.take()
    {
        stdin.write_all(bytes).await?;
        stdin.shutdown().await?;
    }
    let output = child.wait_with_output().await?;
    let code = output.status.code().unwrap_or(-1);
    Ok((
        code,
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    ))
}

pub async fn is_git_repo(cwd: &Path) -> bool {
    matches!(
        run_git(cwd, &["rev-parse", "--is-inside-work-tree"], None).await,
        Ok((0, out, _)) if out.trim() == "true"
    )
}

pub async fn current_branch(cwd: &Path) -> Option<String> {
    if let Ok((0, out, _)) =
        run_git(cwd, &["symbolic-ref", "--quiet", "--short", "HEAD"], None).await
    {
        let trimmed = out.trim();
        if !trimmed.is_empty() {
            return Some(trimmed.to_string());
        }
    }
    if let Ok((0, out, _)) = run_git(cwd, &["rev-parse", "--short", "HEAD"], None).await {
        let trimmed = out.trim();
        if !trimmed.is_empty() {
            return Some(format!("detached@{trimmed}"));
        }
    }
    None
}

pub async fn git_status(cwd: &Path) -> Result<GitStatusSnapshot> {
    if !is_git_repo(cwd).await {
        return Ok(GitStatusSnapshot {
            is_git: false,
            branch: None,
            ahead: 0,
            behind: 0,
            clean: true,
            files: Vec::new(),
        });
    }

    let (code, stdout, _) = run_git(
        cwd,
        &["status", "--porcelain=v1", "--branch", "-uall"],
        None,
    )
    .await?;
    if code != 0 {
        return Ok(GitStatusSnapshot {
            is_git: true,
            branch: current_branch(cwd).await,
            ahead: 0,
            behind: 0,
            clean: true,
            files: Vec::new(),
        });
    }

    let mut branch: Option<String> = None;
    let mut ahead = 0u32;
    let mut behind = 0u32;
    let mut files = Vec::new();

    for line in stdout.lines() {
        if let Some(header) = line.strip_prefix("## ") {
            let bpart = header.split("...").next().unwrap_or(header);
            let cleaned = bpart.trim_start_matches("No commits yet on ").trim();
            if !cleaned.is_empty() {
                branch = Some(cleaned.to_string());
            }
            if let Some(rest) = header.split("ahead ").nth(1)
                && let Some(num) = rest.split(|c: char| !c.is_ascii_digit()).next()
            {
                ahead = num.parse().unwrap_or(0);
            }
            if let Some(rest) = header.split("behind ").nth(1)
                && let Some(num) = rest.split(|c: char| !c.is_ascii_digit()).next()
            {
                behind = num.parse().unwrap_or(0);
            }
            continue;
        }
        if line.len() < 4 {
            continue;
        }
        let bytes = line.as_bytes();
        let x = bytes[0] as char;
        let y = bytes[1] as char;
        let raw_path = line[3..].trim();
        let path = raw_path
            .rsplit_once(" -> ")
            .map(|(_, new)| new)
            .unwrap_or(raw_path)
            .to_string();
        let untracked = x == '?' && y == '?';
        files.push(GitFileStatus {
            path,
            index_status: x.to_string(),
            work_tree_status: y.to_string(),
            staged: !untracked && x != ' ',
            unstaged: untracked || y != ' ',
            untracked,
        });
    }

    let branch = match branch {
        Some(b) => Some(b),
        None => current_branch(cwd).await,
    };

    Ok(GitStatusSnapshot {
        is_git: true,
        branch,
        ahead,
        behind,
        clean: files.is_empty(),
        files,
    })
}

pub async fn handoff_git_summary(cwd: &Path) -> (Option<String>, Option<String>) {
    let Ok(status) = git_status(cwd).await else {
        return (None, None);
    };
    if !status.is_git {
        return (None, None);
    }
    let mut lines = Vec::new();
    if status.files.is_empty() {
        lines.push("Working tree clean.".to_string());
    } else {
        lines.push(format!("Changed files ({}):", status.files.len()));
        for f in status.files.iter().take(25) {
            lines.push(format!(
                "  {}{} {}",
                f.index_status, f.work_tree_status, f.path
            ));
        }
    }
    if let Ok((0, stat, _)) = run_git(cwd, &["diff", "--stat=100", "--no-color"], None).await {
        let trimmed = stat.trim();
        if !trimmed.is_empty() {
            lines.push(format!("Diff stat:\n{trimmed}"));
        }
    }
    (status.branch, Some(lines.join("\n")))
}
