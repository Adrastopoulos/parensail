use std::path::Path;
use std::sync::Arc;

use anyhow::Result;
use serde_json::{Value, json};
use tempfile::TempDir;
use tokio::sync::broadcast;
use trimarun_daemon::config::TrimarunConfig;
use trimarun_daemon::gateway::QuotaTracker;
use trimarun_daemon::mcp::WorkspaceMcpServer;
use trimarun_daemon::orchestrator::Orchestrator;
use trimarun_daemon::orchestrator::policy_engine::evaluate_tool_policy;
use trimarun_daemon::server::DaemonServer;
use trimarun_daemon::storage::Store;
use trimarun_daemon::terminal::TerminalManager;
use trimarun_daemon::vcs;
use trimarun_plugins::PluginManager;
use trimarun_protocol::{
    ApprovalKind, ClientRequest, DiffScope, HarnessId, PermissionMode, PolicyVerdict, QuotaState,
};
use trimarun_symbolic::SymbolicRuntime;

fn init_repo() -> TempDir {
    let dir = TempDir::new().expect("tempdir");
    for args in [
        &["init", "-b", "main"][..],
        &["config", "user.name", "Test User"],
        &["config", "user.email", "test@example.com"],
        &["config", "commit.gpgsign", "false"],
    ] {
        assert!(
            std::process::Command::new("git")
                .args(args)
                .current_dir(dir.path())
                .status()
                .unwrap()
                .success()
        );
    }
    std::fs::write(dir.path().join("lib.rs"), "pub fn v() -> u32 { 1 }\n").unwrap();
    for args in [&["add", "lib.rs"][..], &["commit", "-m", "initial"]] {
        assert!(
            std::process::Command::new("git")
                .args(args)
                .current_dir(dir.path())
                .status()
                .unwrap()
                .success()
        );
    }
    dir
}

fn wasm_tool_bytes(json_out: &str) -> Vec<u8> {
    let esc = json_out.replace('\\', "\\\\").replace('"', "\\\"");
    let len = json_out.len();
    let wat = format!(
        r#"
        (module
          (memory (export "memory") 1)
          (data (i32.const 1024) "{esc}")
          (func (export "alloc") (param i32) (result i32) (i32.const 0))
          (func (export "invoke_tool") (param i32 i32) (result i64)
            (i64.or (i64.shl (i64.const 1024) (i64.const 32)) (i64.const {len}))
          )
        )
        "#
    );
    wat::parse_str(&wat).expect("valid wat")
}

#[tokio::test]
async fn four_diff_scopes_and_protected_branch_guard() -> Result<()> {
    let repo = init_repo();
    let wt_root = TempDir::new()?;

    // 1. Protected-branch guard blocks direct commits on `main` unless unlocked
    let guard_main = vcs::check_protected_branch(repo.path()).await;
    assert!(guard_main.is_protected);
    assert_eq!(guard_main.branch.as_deref(), Some("main"));

    std::fs::write(repo.path().join("lib.rs"), "pub fn v() -> u32 { 2 }\n")?;
    let blocked = vcs::commit_changes(
        repo.path(),
        "direct main commit",
        Some(&["lib.rs".into()]),
        None,
        false,
    )
    .await;
    assert!(blocked.is_err());

    // Revert main before creating worktree
    vcs::revert_file(repo.path(), "lib.rs", false).await?;

    // 2. Spin up feature worktree and verify all 4 diff scopes
    let wt = vcs::create_worktree(repo.path(), wt_root.path(), "feat/scopes", None).await?;
    let wt_path = Path::new(&wt.path);
    assert!(!vcs::check_protected_branch(wt_path).await.is_protected);

    // Commit 1 on feature branch
    std::fs::write(wt_path.join("lib.rs"), "pub fn v() -> u32 { 10 }\n")?;
    let c1 = vcs::commit_changes(
        wt_path,
        "feat: bump to 10",
        Some(&["lib.rs".into()]),
        None,
        false,
    )
    .await?;

    // Working-tree edit after commit 1
    std::fs::write(wt_path.join("lib.rs"), "pub fn v() -> u32 { 20 }\n")?;

    // Scope 1: Uncommitted
    let uncommitted = vcs::git_diff_scoped(wt_path, None, DiffScope::Uncommitted, None).await?;
    assert!(uncommitted.patch.contains("+pub fn v() -> u32 { 20 }"));

    // Scope 2: LatestTurn (explicit turn diff snapshot)
    let turn_snap = vcs::snapshot_uncommitted_patch(wt_path).await?;
    let latest =
        vcs::git_diff_scoped(wt_path, None, DiffScope::LatestTurn, Some(turn_snap)).await?;
    assert_eq!(latest.scope, DiffScope::LatestTurn);
    assert!(latest.patch.contains("+pub fn v() -> u32 { 20 }"));

    // Scope 3: Commit(sha)
    let by_commit =
        vcs::git_diff_scoped(wt_path, None, DiffScope::Commit(c1.sha.clone()), None).await?;
    assert!(by_commit.patch.contains("+pub fn v() -> u32 { 10 }"));

    // Scope 4: AgainstBase (feature branch vs main)
    let vs_base = vcs::git_diff_scoped(wt_path, None, DiffScope::AgainstBase, None).await?;
    assert_eq!(vs_base.base_ref.as_deref(), Some("main"));
    assert!(vs_base.patch.contains("-pub fn v() -> u32 { 1 }"));
    assert!(vs_base.patch.contains("+pub fn v() -> u32 { 20 }"));

    // Commit history log
    let log = vcs::git_log(wt_path, 10).await?;
    assert!(log.len() >= 2);
    assert_eq!(log[0].subject, "feat: bump to 10");

    Ok(())
}

#[tokio::test]
async fn workspace_mcp_server_invokes_steel_symbolic_and_wasm_plugin_tools() -> Result<()> {
    let symbolic = SymbolicRuntime::new()?;
    symbolic.eval(
        r#"
        (define-tool "sym_upper" "Prefix input from Scheme" "{\"type\":\"object\"}"
          (lambda (args) (string-append "SCHEME_OK:" args)))
        (assert-fact! "thread-file" "t-alpha" "src/router.rs")
        (assert-fact! "thread-file" "t-beta" "src/router.rs")
        "#
        .to_string(),
        false,
        None,
    )?;

    let plugins_dir = TempDir::new()?;
    let plugin_src = TempDir::new()?;
    let src_dir = plugin_src.path().join("calc");
    std::fs::create_dir_all(&src_dir)?;
    std::fs::write(
        src_dir.join("plugin.toml"),
        r#"
name = "calc"
version = "1.0.0"
description = "Wasm MCP tool plugin"
entry = "calc.wasm"
capabilities = ["mcp_tools"]

[[mcp_tools]]
name = "wasm_answer"
description = "Returns structured answer from Wasm"
"#,
    )?;
    std::fs::write(
        src_dir.join("calc.wasm"),
        wasm_tool_bytes(r#"{"wasm":"ok","answer":42}"#),
    )?;

    let plugins = PluginManager::new(plugins_dir.path().to_path_buf());
    plugins.install(&src_dir)?;

    let mcp = WorkspaceMcpServer::start(symbolic, plugins).await?;
    let http = reqwest::Client::new();

    // 1. tools/list includes built-ins + Steel symbolic tool + Wasm plugin tool
    let list_resp: Value = http
        .post(&mcp.url)
        .json(&json!({ "jsonrpc": "2.0", "id": 1, "method": "tools/list", "params": {} }))
        .send()
        .await?
        .json()
        .await?;
    let tools = list_resp["result"]["tools"].as_array().unwrap();
    let names: Vec<&str> = tools
        .iter()
        .filter_map(|t| t.get("name").and_then(Value::as_str))
        .collect();
    assert!(names.contains(&"trimarun_query_facts"));
    assert!(names.contains(&"trimarun_check_overlaps"));
    assert!(names.contains(&"sym_upper"));
    assert!(names.contains(&"wasm_answer"));

    // 2. Call built-in cross-worktree overlap tool
    let ov_resp: Value = http
        .post(&mcp.url)
        .json(&json!({
            "jsonrpc": "2.0", "id": 2, "method": "tools/call",
            "params": { "name": "trimarun_check_overlaps", "arguments": {} }
        }))
        .send()
        .await?
        .json()
        .await?;
    let ov_text = ov_resp["result"]["content"][0]["text"].as_str().unwrap();
    assert!(ov_text.contains("src/router.rs"));

    // 3. Call Steel Scheme tool
    let sym_resp: Value = http
        .post(&mcp.url)
        .json(&json!({
            "jsonrpc": "2.0", "id": 3, "method": "tools/call",
            "params": { "name": "sym_upper", "arguments": { "k": "v" } }
        }))
        .send()
        .await?
        .json()
        .await?;
    assert!(
        sym_resp["result"]["content"][0]["text"]
            .as_str()
            .unwrap()
            .contains("SCHEME_OK:")
    );

    // 4. Call Wasm plugin tool
    let wasm_resp: Value = http
        .post(&mcp.url)
        .json(&json!({
            "jsonrpc": "2.0", "id": 4, "method": "tools/call",
            "params": { "name": "wasm_answer", "arguments": {} }
        }))
        .send()
        .await?
        .json()
        .await?;
    assert!(
        wasm_resp["result"]["content"][0]["text"]
            .as_str()
            .unwrap()
            .contains("\"answer\":42")
    );

    Ok(())
}

#[tokio::test]
async fn quota_tracker_and_symbolic_policy_engine_integration() -> Result<()> {
    let symbolic = SymbolicRuntime::new()?;
    let (ev_tx, _ev_rx) = broadcast::channel(64);
    let qt = QuotaTracker::new(ev_tx, Some(symbolic.clone()));

    let mut hdrs = reqwest::header::HeaderMap::new();
    hdrs.insert("x-ratelimit-remaining-requests", "0".parse().unwrap());
    hdrs.insert("retry-after", "15".parse().unwrap());
    let throttled = qt.record_response("claude", 429, &hdrs, Some("rate_limit_error"));
    assert_eq!(throttled.state, QuotaState::Throttled);
    assert_eq!(throttled.retry_after_secs, Some(15));

    let throttled_facts = symbolic.query_facts(Some("harness-throttled".into()), vec![])?;
    assert_eq!(throttled_facts.len(), 1);
    assert_eq!(throttled_facts[0].args, vec!["claude"]);

    let exhausted = qt.record_response(
        "codex",
        429,
        &reqwest::header::HeaderMap::new(),
        Some("insufficient_quota: billing limit reached"),
    );
    assert_eq!(exhausted.state, QuotaState::Exhausted);
    let degraded = symbolic.query_facts(Some("harness-degraded".into()), vec![])?;
    assert_eq!(degraded.len(), 1);
    assert_eq!(degraded[0].args, vec!["codex"]);

    // Symbolic policy engine
    symbolic.assert_fact(
        "auto-approve",
        vec!["claude".into(), "Bash".into(), "cargo test*".into()],
    )?;
    symbolic.assert_fact(
        "auto-deny",
        vec!["*".into(), "Bash".into(), "rm -rf*".into()],
    )?;

    let d1 = evaluate_tool_policy(
        PermissionMode::Symbolic,
        HarnessId::Claude,
        ApprovalKind::Command,
        "Bash",
        "cargo test --workspace",
        &symbolic,
    );
    assert_eq!(d1.verdict, PolicyVerdict::Allow);

    let d2 = evaluate_tool_policy(
        PermissionMode::Symbolic,
        HarnessId::Claude,
        ApprovalKind::Command,
        "Bash",
        "rm -rf /",
        &symbolic,
    );
    assert_eq!(d2.verdict, PolicyVerdict::Deny);

    // RPC roundtrip on DaemonServer for symbolic & facts endpoints
    let data = TempDir::new()?;
    let cfg = TrimarunConfig {
        data_dir: data.path().to_path_buf(),
        ..Default::default()
    };
    let store = Store::open_in_memory()?;
    let (ev2, _) = broadcast::channel(64);
    let orch = Orchestrator::with_driver(
        cfg,
        store,
        ev2.clone(),
        Arc::new(trimarun_daemon::harnesses::LiveHarnessDriver),
    );
    let server = DaemonServer::new(orch, TerminalManager::new(ev2));
    let _ = server.start_mcp_server().await?;

    let eval_val = server
        .dispatch(ClientRequest::SymbolicEval {
            code: r#"(+ 20 22)"#.to_string(),
            stage_only: false,
            exercise: None,
        })
        .await?;
    assert_eq!(eval_val["value"], "42");
    Ok(())
}
