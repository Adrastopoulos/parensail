use std::path::Path;

use anyhow::Result;
use trimarun_protocol::{CommitSummary, DiffResult, DiffScope, GitFileStatus};

use super::diff_parser::extract_changed_paths;
use super::{git_status, is_git_repo, run_git};

pub async fn git_diff(cwd: &Path, path: Option<&str>) -> Result<DiffResult> {
    git_diff_scoped(cwd, path, DiffScope::Uncommitted, None).await
}

pub async fn snapshot_uncommitted_patch(cwd: &Path) -> Result<(String, Vec<String>)> {
    let diff = git_diff(cwd, None).await?;
    let mut combined = diff.staged_patch;
    if !diff.patch.is_empty() {
        if !combined.is_empty() && !combined.ends_with('\n') {
            combined.push('\n');
        }
        combined.push_str(&diff.patch);
    }
    let files = extract_changed_paths(&combined);
    Ok((combined, files))
}

pub async fn git_diff_scoped(
    cwd: &Path,
    path: Option<&str>,
    scope: DiffScope,
    latest_turn_override: Option<(String, Vec<String>)>,
) -> Result<DiffResult> {
    let status = git_status(cwd).await?;
    if !status.is_git {
        return Ok(DiffResult {
            scope,
            patch: String::new(),
            staged_patch: String::new(),
            files: Vec::new(),
            base_ref: None,
            commit_sha: None,
        });
    }

    match scope {
        DiffScope::Uncommitted => diff_uncommitted(cwd, path, status.files).await,
        DiffScope::LatestTurn => {
            if let Some((patch, touched)) = latest_turn_override {
                let files = touched
                    .into_iter()
                    .filter(|p| path.map(|f| f == p).unwrap_or(true))
                    .map(|p| GitFileStatus {
                        path: p,
                        index_status: " ".to_string(),
                        work_tree_status: "M".to_string(),
                        staged: false,
                        unstaged: true,
                        untracked: false,
                    })
                    .collect();
                return Ok(DiffResult {
                    scope: DiffScope::LatestTurn,
                    patch,
                    staged_patch: String::new(),
                    files,
                    base_ref: None,
                    commit_sha: None,
                });
            }
            // Fall back to uncommitted if no turn diff snapshot was recorded yet.
            let mut res = diff_uncommitted(cwd, path, status.files).await?;
            res.scope = DiffScope::LatestTurn;
            Ok(res)
        }
        DiffScope::Commit(sha) => diff_commit(cwd, &sha, path).await,
        DiffScope::AgainstBase => diff_against_base(cwd, path).await,
    }
}

async fn diff_uncommitted(
    cwd: &Path,
    path: Option<&str>,
    files: Vec<GitFileStatus>,
) -> Result<DiffResult> {
    let mut unstaged_args = vec!["diff", "--no-color", "--no-ext-diff"];
    let mut staged_args = vec!["diff", "--cached", "--no-color", "--no-ext-diff"];
    if let Some(p) = path {
        unstaged_args.extend(["--", p]);
        staged_args.extend(["--", p]);
    }

    let (u_code, mut patch, _) = run_git(cwd, &unstaged_args, None).await?;
    if u_code != 0 {
        patch.clear();
    }
    let (s_code, mut staged_patch, _) = run_git(cwd, &staged_args, None).await?;
    if s_code != 0 {
        staged_patch.clear();
    }

    for f in files
        .iter()
        .filter(|f| f.untracked && path.map(|p| p == f.path).unwrap_or(true))
        .take(20)
    {
        let abs = cwd.join(&f.path);
        if !abs.is_file() {
            continue;
        }
        let abs_str = abs.to_string_lossy().into_owned();
        let (_, out, _) = run_git(
            cwd,
            &[
                "diff",
                "--no-index",
                "--no-color",
                "--",
                "/dev/null",
                &abs_str,
            ],
            None,
        )
        .await?;
        if !out.is_empty() {
            if !patch.is_empty() && !patch.ends_with('\n') {
                patch.push('\n');
            }
            patch.push_str(&out.replace(&abs_str, &f.path));
        }
    }

    Ok(DiffResult {
        scope: DiffScope::Uncommitted,
        patch,
        staged_patch,
        files,
        base_ref: None,
        commit_sha: None,
    })
}

async fn diff_commit(cwd: &Path, sha: &str, path: Option<&str>) -> Result<DiffResult> {
    let mut args = vec![
        "show",
        "--format=",
        "--no-color",
        "--no-ext-diff",
        "--patch",
        sha,
    ];
    if let Some(p) = path {
        args.extend(["--", p]);
    }
    let (code, patch, _) = run_git(cwd, &args, None).await?;
    let patch = if code == 0 { patch } else { String::new() };
    let files = extract_changed_paths(&patch)
        .into_iter()
        .map(|p| GitFileStatus {
            path: p,
            index_status: "M".to_string(),
            work_tree_status: " ".to_string(),
            staged: true,
            unstaged: false,
            untracked: false,
        })
        .collect();
    Ok(DiffResult {
        scope: DiffScope::Commit(sha.to_string()),
        patch,
        staged_patch: String::new(),
        files,
        base_ref: None,
        commit_sha: Some(sha.to_string()),
    })
}

async fn resolve_base_ref(cwd: &Path) -> Option<String> {
    for candidate in ["origin/main", "main", "origin/master", "master"] {
        if matches!(
            run_git(cwd, &["rev-parse", "--verify", "--quiet", candidate], None).await,
            Ok((0, _, _))
        ) {
            return Some(candidate.to_string());
        }
    }
    None
}

async fn diff_against_base(cwd: &Path, path: Option<&str>) -> Result<DiffResult> {
    let base_ref = resolve_base_ref(cwd).await;
    let Some(ref base) = base_ref else {
        return Ok(DiffResult {
            scope: DiffScope::AgainstBase,
            patch: String::new(),
            staged_patch: String::new(),
            files: Vec::new(),
            base_ref: None,
            commit_sha: None,
        });
    };
    let merge_base = run_git(cwd, &["merge-base", base, "HEAD"], None)
        .await
        .ok()
        .filter(|(c, _, _)| *c == 0)
        .map(|(_, out, _)| out.trim().to_string())
        .filter(|s| !s.is_empty())
        .unwrap_or_else(|| base.clone());

    let mut args = vec!["diff", "--no-color", "--no-ext-diff", &merge_base];
    if let Some(p) = path {
        args.extend(["--", p]);
    }
    let (code, patch, _) = run_git(cwd, &args, None).await?;
    let patch = if code == 0 { patch } else { String::new() };
    let files = extract_changed_paths(&patch)
        .into_iter()
        .map(|p| GitFileStatus {
            path: p,
            index_status: "M".to_string(),
            work_tree_status: " ".to_string(),
            staged: false,
            unstaged: true,
            untracked: false,
        })
        .collect();
    Ok(DiffResult {
        scope: DiffScope::AgainstBase,
        patch,
        staged_patch: String::new(),
        files,
        base_ref,
        commit_sha: None,
    })
}

pub async fn git_log(cwd: &Path, limit: usize) -> Result<Vec<CommitSummary>> {
    if !is_git_repo(cwd).await {
        return Ok(Vec::new());
    }
    let max_arg = format!("-n{}", limit.clamp(1, 100));
    let (code, stdout, _) = run_git(
        cwd,
        &["log", &max_arg, "--format=%H%x1f%h%x1f%s%x1f%an%x1f%ct"],
        None,
    )
    .await?;
    if code != 0 {
        return Ok(Vec::new());
    }
    let mut out = Vec::new();
    for line in stdout.lines() {
        let parts: Vec<&str> = line.split('\x1f').collect();
        if parts.len() >= 5 {
            out.push(CommitSummary {
                sha: parts[0].to_string(),
                short_sha: parts[1].to_string(),
                subject: parts[2].to_string(),
                author: parts[3].to_string(),
                timestamp: parts[4].parse().unwrap_or(0),
            });
        }
    }
    Ok(out)
}
