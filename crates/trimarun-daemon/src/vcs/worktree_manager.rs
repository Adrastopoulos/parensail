use std::fs;
use std::path::{Path, PathBuf};

use anyhow::{Result, anyhow};
use trimarun_protocol::WorktreeInfo;

use super::{git_status, is_git_repo, run_git};

pub async fn list_worktrees(cwd: &Path) -> Result<Vec<WorktreeInfo>> {
    if !is_git_repo(cwd).await {
        return Ok(Vec::new());
    }
    let (code, stdout, _) = run_git(cwd, &["worktree", "list", "--porcelain"], None).await?;
    if code != 0 {
        return Ok(Vec::new());
    }
    let mut out = Vec::new();
    for (idx, block) in stdout
        .trim()
        .split("\n\n")
        .filter(|b| !b.is_empty())
        .enumerate()
    {
        let mut path = String::new();
        let mut head = String::new();
        let mut branch = None;
        let mut detached = false;
        for line in block.lines() {
            if let Some(p) = line.strip_prefix("worktree ") {
                path = p.trim().to_string();
            } else if let Some(h) = line.strip_prefix("HEAD ") {
                head = h.trim().to_string();
            } else if let Some(b) = line.strip_prefix("branch ") {
                branch = Some(b.trim().trim_start_matches("refs/heads/").to_string());
            } else if line.trim() == "detached" {
                detached = true;
            }
        }
        if !path.is_empty() {
            out.push(WorktreeInfo {
                path,
                head,
                branch,
                is_main: idx == 0,
                detached,
            });
        }
    }
    Ok(out)
}

pub async fn create_worktree(
    repo_root: &Path,
    worktrees_root: &Path,
    branch_name: &str,
    base_ref: Option<&str>,
) -> Result<WorktreeInfo> {
    if !is_git_repo(repo_root).await {
        return Err(anyhow!("directory is not a Git repository"));
    }
    let safe_branch: String = branch_name
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || matches!(c, '.' | '_' | '/' | '-') {
                c
            } else {
                '-'
            }
        })
        .collect::<String>()
        .trim_matches('/')
        .to_string();
    if safe_branch.is_empty() {
        return Err(anyhow!("invalid branch name"));
    }

    let repo_name = repo_root
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or("repo");
    let dir_slug = safe_branch.replace('/', "__");
    let target_dir: PathBuf = worktrees_root.join(repo_name).join(&dir_slug);
    if let Some(parent) = target_dir.parent() {
        fs::create_dir_all(parent)?;
    }

    let ref_name = format!("refs/heads/{safe_branch}");
    let branch_exists = matches!(
        run_git(
            repo_root,
            &["show-ref", "--verify", "--quiet", &ref_name],
            None
        )
        .await,
        Ok((0, _, _))
    );
    let target_str = target_dir.to_string_lossy().into_owned();
    let (code, _, stderr) = if branch_exists {
        run_git(
            repo_root,
            &["worktree", "add", "--quiet", &target_str, &safe_branch],
            None,
        )
        .await?
    } else {
        let base = base_ref.unwrap_or("HEAD");
        run_git(
            repo_root,
            &[
                "worktree",
                "add",
                "--quiet",
                "-b",
                &safe_branch,
                &target_str,
                base,
            ],
            None,
        )
        .await?
    };
    if code != 0 {
        return Err(anyhow!("git worktree add failed: {}", stderr.trim()));
    }

    let canonical = fs::canonicalize(&target_dir).unwrap_or(target_dir);
    let (_, head_out, _) = run_git(&canonical, &["rev-parse", "HEAD"], None).await?;
    Ok(WorktreeInfo {
        path: canonical.to_string_lossy().into_owned(),
        head: head_out.trim().to_string(),
        branch: Some(safe_branch),
        is_main: false,
        detached: false,
    })
}

pub async fn remove_worktree(repo_root: &Path, worktree_path: &Path, force: bool) -> Result<()> {
    if !force && worktree_path.exists() {
        let status = git_status(worktree_path).await?;
        if !status.clean {
            return Err(anyhow!(
                "worktree has uncommitted changes; commit, revert, or pass force"
            ));
        }
    }
    let path_str = worktree_path.to_string_lossy().into_owned();
    let args: Vec<&str> = if force {
        vec!["worktree", "remove", "--force", &path_str]
    } else {
        vec!["worktree", "remove", &path_str]
    };
    let (code, _, stderr) = run_git(repo_root, &args, None).await?;
    if code != 0 {
        return Err(anyhow!("git worktree remove failed: {}", stderr.trim()));
    }
    Ok(())
}
