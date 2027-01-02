use std::collections::HashMap;
use std::path::Path;
use std::process::Stdio;
use std::time::Duration;

use anyhow::Result;
use tokio::process::{Child, Command};

const KEEP_ENV_VARS: &[&str] = &["LANG", "LC_ALL", "LC_CTYPE", "TERM", "TMPDIR", "TZ", "USER"];

pub fn clean_path(workspace: &Path) -> String {
    let canonical_ws = std::fs::canonicalize(workspace).ok();
    let raw = std::env::var("PATH").unwrap_or_default();
    let mut parts: Vec<String> = raw
        .split(':')
        .filter(|entry| {
            let p = Path::new(entry);
            if !p.is_absolute() {
                return false;
            }
            if let (Some(ws), Ok(canon)) = (&canonical_ws, std::fs::canonicalize(p))
                && canon.starts_with(ws)
            {
                return false;
            }
            true
        })
        .map(str::to_string)
        .collect();

    if let Some(home) = dirs::home_dir() {
        let local_bin = home.join(".local/bin").to_string_lossy().into_owned();
        if !parts.contains(&local_bin) {
            parts.push(local_bin);
        }
    }
    parts.join(":")
}

pub fn spawn_in_process_group(
    program: &str,
    args: &[String],
    cwd: &Path,
    home: &Path,
    extra_env: &HashMap<String, String>,
) -> Result<Child> {
    let mut cmd = Command::new(program);
    cmd.args(args)
        .current_dir(cwd)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .env_clear();

    for key in KEEP_ENV_VARS {
        if let Ok(val) = std::env::var(key) {
            cmd.env(key, val);
        }
    }
    cmd.env("PATH", clean_path(cwd));
    cmd.env("HOME", home);
    for (k, v) in extra_env {
        cmd.env(k, v);
    }

    unsafe {
        cmd.pre_exec(|| {
            libc::setsid();
            Ok(())
        });
    }

    Ok(cmd.spawn()?)
}

pub async fn terminate_process_group(child: &mut Child) {
    if let Some(pid) = child.id() {
        let pgid = pid as libc::pid_t;
        unsafe {
            libc::killpg(pgid, libc::SIGTERM);
        }
        let exited = tokio::time::timeout(Duration::from_millis(800), child.wait()).await;
        if exited.is_err() {
            unsafe {
                libc::killpg(pgid, libc::SIGKILL);
            }
            let _ = child.kill().await;
            let _ = child.wait().await;
        }
    } else {
        let _ = child.kill().await;
        let _ = child.wait().await;
    }
}
