use std::fs;
use std::path::Path;

use anyhow::{Result, anyhow};

use super::{git_status, run_git};

pub async fn stage_files(cwd: &Path, paths: Option<&[String]>) -> Result<()> {
    let mut args: Vec<&str> = vec!["add"];
    if let Some(ps) = paths.filter(|p| !p.is_empty()) {
        args.push("--");
        args.extend(ps.iter().map(String::as_str));
    } else {
        args.push("-A");
    }
    let (code, _, stderr) = run_git(cwd, &args, None).await?;
    if code != 0 {
        return Err(anyhow!("git add failed: {}", stderr.trim()));
    }
    Ok(())
}

pub async fn unstage_files(cwd: &Path, paths: Option<&[String]>) -> Result<()> {
    let mut args: Vec<&str> = vec!["reset", "HEAD"];
    if let Some(ps) = paths.filter(|p| !p.is_empty()) {
        args.push("--");
        args.extend(ps.iter().map(String::as_str));
    }
    let (code, _, stderr) = run_git(cwd, &args, None).await?;
    if code != 0 {
        return Err(anyhow!("git reset failed: {}", stderr.trim()));
    }
    Ok(())
}

pub async fn apply_patch(cwd: &Path, patch: &str, cached: bool, reverse: bool) -> Result<()> {
    let mut args = vec!["apply", "--unidiff-zero"];
    if cached {
        args.push("--cached");
    }
    if reverse {
        args.push("--reverse");
    }
    let (code, _, stderr) = run_git(cwd, &args, Some(patch.as_bytes())).await?;
    if code != 0 {
        return Err(anyhow!("git apply failed: {}", stderr.trim()));
    }
    Ok(())
}

pub async fn revert_file(cwd: &Path, path: &str, staged: bool) -> Result<()> {
    let status = git_status(cwd).await?;
    if let Some(entry) = status.files.iter().find(|f| f.path == path)
        && entry.untracked
    {
        let abs = crate::fs::confine_path(cwd, path)?;
        if abs.is_dir() {
            fs::remove_dir_all(&abs)?;
        } else if abs.exists() {
            fs::remove_file(&abs)?;
        }
        return Ok(());
    }
    if staged {
        unstage_files(cwd, Some(&[path.to_string()])).await?;
    }
    let (code, _, stderr) = run_git(cwd, &["checkout", "--", path], None).await?;
    if code != 0 {
        return Err(anyhow!("git checkout failed: {}", stderr.trim()));
    }
    Ok(())
}
