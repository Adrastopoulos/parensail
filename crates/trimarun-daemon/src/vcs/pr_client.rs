use std::path::Path;
use std::process::Stdio;

use anyhow::{Result, anyhow};
use tokio::process::Command;
use trimarun_protocol::{PrCheckSummary, PrInfo};

use super::branch_guard::check_protected_branch;
use super::{is_git_repo, run_git};

async fn run_gh(cwd: &Path, args: &[&str]) -> Result<(i32, String, String)> {
    let output = Command::new("gh")
        .args(args)
        .current_dir(cwd)
        .env("GH_PROMPT_DISABLED", "1")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .await?;
    Ok((
        output.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    ))
}

pub fn parse_pr_json(val: &serde_json::Value) -> Option<PrInfo> {
    let number = val.get("number")?.as_u64()?;
    let title = val.get("title")?.as_str()?.to_string();
    let url = val.get("url")?.as_str()?.to_string();
    let state = val
        .get("state")
        .and_then(|v| v.as_str())
        .unwrap_or("OPEN")
        .to_string();
    let is_draft = val
        .get("isDraft")
        .and_then(|v| v.as_bool())
        .unwrap_or(false);
    let review_decision = val
        .get("reviewDecision")
        .and_then(|v| v.as_str())
        .filter(|s| !s.is_empty())
        .map(str::to_string);

    let mut checks = PrCheckSummary::default();
    if let Some(arr) = val.get("statusCheckRollup").and_then(|v| v.as_array()) {
        for item in arr {
            checks.total += 1;
            let conclusion = item
                .get("conclusion")
                .and_then(|v| v.as_str())
                .unwrap_or("");
            let status = item
                .get("status")
                .and_then(|v| v.as_str())
                .or_else(|| item.get("state").and_then(|v| v.as_str()))
                .unwrap_or("");
            match (
                conclusion.to_ascii_uppercase().as_str(),
                status.to_ascii_uppercase().as_str(),
            ) {
                ("SUCCESS" | "SKIPPED" | "NEUTRAL", _) | ("", "SUCCESS") => checks.passed += 1,
                ("FAILURE" | "TIMED_OUT" | "CANCELLED" | "ACTION_REQUIRED" | "ERROR", _)
                | ("", "FAILURE" | "ERROR") => checks.failed += 1,
                _ => checks.pending += 1,
            }
        }
    }

    Some(PrInfo {
        number,
        title,
        url,
        state,
        is_draft,
        review_decision,
        checks,
    })
}

pub async fn git_pr_status(cwd: &Path) -> Result<Option<PrInfo>> {
    if !is_git_repo(cwd).await {
        return Ok(None);
    }
    let Ok((code, stdout, _)) = run_gh(
        cwd,
        &[
            "pr",
            "view",
            "--json",
            "number,title,url,state,isDraft,reviewDecision,statusCheckRollup",
        ],
    )
    .await
    else {
        return Ok(None);
    };
    if code != 0 || stdout.trim().is_empty() {
        return Ok(None);
    }
    let val: serde_json::Value = match serde_json::from_str(&stdout) {
        Ok(v) => v,
        Err(_) => return Ok(None),
    };
    Ok(parse_pr_json(&val))
}

pub async fn git_create_pr(
    cwd: &Path,
    title: Option<&str>,
    body: Option<&str>,
    draft: bool,
) -> Result<PrInfo> {
    if !is_git_repo(cwd).await {
        return Err(anyhow!("directory is not a Git repository"));
    }
    let guard = check_protected_branch(cwd).await;
    if guard.is_protected {
        return Err(anyhow!(
            "cannot push or open a PR directly from protected branch `{}`",
            guard.branch.as_deref().unwrap_or("main")
        ));
    }
    let (push_code, _, push_err) = run_git(cwd, &["push", "-u", "origin", "HEAD"], None).await?;
    if push_code != 0 {
        return Err(anyhow!("git push failed: {}", push_err.trim()));
    }

    let mut args: Vec<&str> = vec!["pr", "create"];
    if draft {
        args.push("--draft");
    }
    if let Some(t) = title.map(str::trim).filter(|s| !s.is_empty()) {
        args.push("--title");
        args.push(t);
        args.push("--body");
        args.push(body.unwrap_or(""));
    } else {
        args.push("--fill");
    }
    let (code, stdout, stderr) = run_gh(cwd, &args)
        .await
        .map_err(|e| anyhow!("failed to invoke `gh` CLI: {e}"))?;
    if code != 0 {
        let detail = if !stderr.trim().is_empty() {
            stderr.trim()
        } else {
            stdout.trim()
        };
        return Err(anyhow!("gh pr create failed: {detail}"));
    }
    if let Some(info) = git_pr_status(cwd).await? {
        return Ok(info);
    }
    let url = stdout.trim().to_string();
    Ok(PrInfo {
        number: url
            .rsplit('/')
            .next()
            .and_then(|s| s.parse().ok())
            .unwrap_or(0),
        title: title.unwrap_or("Pull Request").to_string(),
        url,
        state: "OPEN".to_string(),
        is_draft: draft,
        review_decision: None,
        checks: PrCheckSummary::default(),
    })
}
