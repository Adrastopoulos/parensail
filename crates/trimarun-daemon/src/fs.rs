use std::fs;
use std::path::{Path, PathBuf};
use std::process::Stdio;

use anyhow::{Result, anyhow};
use tokio::process::Command;
use trimarun_protocol::FileContent;

const MAX_FILE_BYTES: u64 = 4 * 1024 * 1024;
const IGNORED_DIRS: &[&str] = &[
    ".git",
    "node_modules",
    "target",
    "dist",
    ".next",
    ".turbo",
    "__pycache__",
    ".venv",
];

pub fn confine_path(workspace_root: &Path, requested: &str) -> Result<PathBuf> {
    if requested.is_empty() || requested.contains('\0') {
        return Err(anyhow!("invalid file path"));
    }
    let canonical_root = fs::canonicalize(workspace_root)?;
    let candidate = if Path::new(requested).is_absolute() {
        PathBuf::from(requested)
    } else {
        canonical_root.join(requested)
    };
    let resolved = if candidate.exists() {
        fs::canonicalize(&candidate)?
    } else if let Some(parent) = candidate.parent() {
        let mut ancestor = parent.to_path_buf();
        let mut suffix_parts = Vec::new();
        if let Some(name) = candidate.file_name() {
            suffix_parts.push(name.to_os_string());
        }
        while !ancestor.exists() {
            if let Some(name) = ancestor.file_name() {
                suffix_parts.push(name.to_os_string());
            }
            if !ancestor.pop() {
                break;
            }
        }
        let mut base = fs::canonicalize(&ancestor)?;
        for part in suffix_parts.into_iter().rev() {
            base.push(part);
        }
        base
    } else {
        candidate
    };

    if resolved != canonical_root && !resolved.starts_with(&canonical_root) {
        return Err(anyhow!("path escapes workspace root"));
    }
    Ok(resolved)
}

pub async fn list_workspace_files(workspace_root: &Path, limit: usize) -> Result<Vec<String>> {
    if let Ok(output) = Command::new("git")
        .args(["ls-files", "--cached", "--others", "--exclude-standard"])
        .current_dir(workspace_root)
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .output()
        .await
        && output.status.success()
    {
        let text = String::from_utf8_lossy(&output.stdout);
        let files: Vec<String> = text
            .lines()
            .filter(|l| !l.is_empty())
            .take(limit)
            .map(str::to_string)
            .collect();
        if !files.is_empty() {
            return Ok(files);
        }
    }

    let root = workspace_root.to_path_buf();
    tokio::task::spawn_blocking(move || {
        let mut out = Vec::new();
        walk_dir(&root, &root, limit, &mut out);
        out.sort();
        Ok(out)
    })
    .await?
}

fn walk_dir(root: &Path, dir: &Path, limit: usize, out: &mut Vec<String>) {
    if out.len() >= limit {
        return;
    }
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        if out.len() >= limit {
            return;
        }
        let path = entry.path();
        let name = entry.file_name();
        let name_str = name.to_string_lossy();
        if path.is_dir() {
            if !IGNORED_DIRS.contains(&name_str.as_ref()) {
                walk_dir(root, &path, limit, out);
            }
        } else if path.is_file()
            && let Ok(rel) = path.strip_prefix(root)
        {
            out.push(rel.to_string_lossy().into_owned());
        }
    }
}

pub fn read_workspace_file(
    workspace_root: &Path,
    requested: &str,
    line: Option<usize>,
    limit: Option<usize>,
) -> Result<FileContent> {
    let abs = confine_path(workspace_root, requested)?;
    let meta = fs::metadata(&abs)?;
    if !meta.is_file() {
        return Err(anyhow!("not a regular file"));
    }
    if meta.len() > MAX_FILE_BYTES {
        return Err(anyhow!("file exceeds 4 MiB limit"));
    }
    let mut content = fs::read_to_string(&abs)?;
    if line.is_some() || limit.is_some() {
        let lines: Vec<&str> = content.lines().collect();
        let start = line.unwrap_or(1).saturating_sub(1).min(lines.len());
        let end = limit
            .map(|l| start.saturating_add(l).min(lines.len()))
            .unwrap_or(lines.len());
        content = lines[start..end].join("\n");
    }
    let canonical_root = fs::canonicalize(workspace_root)?;
    let rel = abs
        .strip_prefix(&canonical_root)
        .unwrap_or(&abs)
        .to_string_lossy()
        .into_owned();
    Ok(FileContent {
        path: rel,
        content,
        size: meta.len(),
    })
}

pub fn write_workspace_file(
    workspace_root: &Path,
    requested: &str,
    content: &str,
) -> Result<(String, usize)> {
    let abs = confine_path(workspace_root, requested)?;
    if let Some(parent) = abs.parent() {
        fs::create_dir_all(parent)?;
    }
    fs::write(&abs, content.as_bytes())?;
    let canonical_root = fs::canonicalize(workspace_root)?;
    let rel = abs
        .strip_prefix(&canonical_root)
        .unwrap_or(&abs)
        .to_string_lossy()
        .into_owned();
    Ok((rel, content.len()))
}
