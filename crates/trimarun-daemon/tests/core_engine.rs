use std::path::Path;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use anyhow::Result;
use base64::Engine;
use tempfile::TempDir;
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpListener;
use tokio::sync::{Notify, broadcast, mpsc, watch};
use trimarun_daemon::client::DaemonClient;
use trimarun_daemon::config::TrimarunConfig;
use trimarun_daemon::fs::{confine_path, read_workspace_file, write_workspace_file};
use trimarun_daemon::gateway::{GatewayProfileConfig, LocalGatewayMux, jwt_exp_secs};
use trimarun_daemon::harnesses::{
    ApprovalPrompt, BoxFuture, HarnessDriver, SteerCommand, TurnOutcome, TurnRequest, TurnSink,
};
use trimarun_daemon::orchestrator::Orchestrator;
use trimarun_daemon::server::DaemonServer;
use trimarun_daemon::storage::Store;
use trimarun_daemon::terminal::TerminalManager;
use trimarun_daemon::vcs as git;
use trimarun_protocol::{
    ApprovalKind, ApprovalStatus, AsideStatus, ClientRequest, HarnessId, MessageRole,
    MessageStatus, MidTurnAction, PendingKind, PendingStatus, PermissionMode, TerminalInfo,
    ThreadStatus, TokenUsage,
};

fn init_temp_git_repo() -> TempDir {
    let dir = TempDir::new().expect("tempdir");
    let run = |args: &[&str]| {
        let status = std::process::Command::new("git")
            .args(args)
            .current_dir(dir.path())
            .env("GIT_AUTHOR_NAME", "Test User")
            .env("GIT_AUTHOR_EMAIL", "test@example.com")
            .env("GIT_COMMITTER_NAME", "Test User")
            .env("GIT_COMMITTER_EMAIL", "test@example.com")
            .status()
            .expect("git");
        assert!(status.success(), "git {args:?} failed");
    };
    run(&["init", "-b", "main"]);
    run(&["config", "user.name", "Test User"]);
    run(&["config", "user.email", "test@example.com"]);
    run(&["config", "commit.gpgsign", "false"]);
    std::fs::write(dir.path().join("hello.txt"), "hello world\n").unwrap();
    run(&["add", "hello.txt"]);
    run(&["commit", "-m", "initial commit"]);
    dir
}

#[test]
fn sqlite_store_recovery_marks_in_flight_work_cleanly() -> Result<()> {
    let store = Store::open_in_memory()?;
    let proj = store.upsert_project("demo", "/tmp/demo", true, Some("main"))?;
    let mut thread = store.create_thread(
        &proj.id,
        "demo thread",
        "/tmp/demo",
        None,
        Some("main"),
        HarnessId::Claude,
        "default",
        None,
        PermissionMode::Workspace,
    )?;
    thread.status = ThreadStatus::Running;
    thread.active_turn_id = Some("turn-1".to_string());
    store.save_thread(&thread)?;

    let msg = store.append_message(
        &thread.id,
        MessageRole::Assistant,
        Some(HarnessId::Claude),
        "partial...",
        Some("turn-1"),
        MessageStatus::Streaming,
    )?;
    store.create_pending_input(
        "steer-1",
        &thread.id,
        PendingKind::Steer,
        "wait",
        PendingStatus::Sent,
    )?;

    store.recover_on_startup()?;

    let recovered = store.get_thread(&thread.id)?.unwrap();
    assert_eq!(recovered.status, ThreadStatus::Idle);
    assert!(recovered.interrupted);
    assert!(recovered.active_turn_id.is_none());

    let msgs = store.list_messages(&thread.id)?;
    assert_eq!(
        msgs.iter().find(|m| m.id == msg.id).unwrap().status,
        MessageStatus::Interrupted
    );

    let pending = store.list_pending_inputs(&thread.id)?;
    assert_eq!(pending[0].status, PendingStatus::Undelivered);
    Ok(())
}

#[tokio::test]
async fn git_worktree_diff_stage_revert_and_attribution_commit() -> Result<()> {
    let repo = init_temp_git_repo();
    let wt_root = TempDir::new()?;

    let wt = git::create_worktree(repo.path(), wt_root.path(), "feat/test-branch", None).await?;
    assert_eq!(wt.branch.as_deref(), Some("feat/test-branch"));
    let wt_path = Path::new(&wt.path);
    assert!(wt_path.join("hello.txt").exists());

    // Edit and check diff + status
    std::fs::write(wt_path.join("hello.txt"), "hello trimarun\n").unwrap();
    std::fs::write(wt_path.join("extra.txt"), "temp\n").unwrap();

    let diff = git::git_diff(wt_path, None).await?;
    assert!(diff.patch.contains("+hello trimarun"));
    assert!(
        diff.files
            .iter()
            .any(|f| f.path == "extra.txt" && f.untracked)
    );

    // Revert untracked file
    git::revert_file(wt_path, "extra.txt", false).await?;
    assert!(!wt_path.join("extra.txt").exists());

    // Refuse non-force removal while dirty
    assert!(
        git::remove_worktree(repo.path(), wt_path, false)
            .await
            .is_err()
    );

    // Stage and commit with git-ai attribution trailers
    git::stage_files(wt_path, Some(&["hello.txt".to_string()])).await?;
    let commit = git::commit_changes(
        wt_path,
        "feat: update greeting",
        None,
        Some(&git::AttributionMeta {
            harness: HarnessId::Codex,
            model: "gpt-5.4".to_string(),
            effort: Some(trimarun_protocol::EffortLevel::High),
            session_id: Some("sess-123".to_string()),
        }),
        false,
    )
    .await?;
    assert!(!commit.sha.is_empty());

    let log_out = std::process::Command::new("git")
        .args(["log", "-1", "--format=%B"])
        .current_dir(wt_path)
        .output()?;
    let body = String::from_utf8_lossy(&log_out.stdout);
    assert!(body.contains("AI-Agent: codex"));
    assert!(body.contains("AI-Model: gpt-5.4"));
    assert!(body.contains("AI-Effort: high"));
    assert!(body.contains("AI-Session-Id: sess-123"));

    // Clean worktree removes cleanly
    git::remove_worktree(repo.path(), wt_path, false).await?;
    Ok(())
}

#[test]
fn workspace_fs_blocks_path_traversal() -> Result<()> {
    let dir = TempDir::new()?;
    write_workspace_file(dir.path(), "src/a.txt", "line1\nline2\n")?;
    let read = read_workspace_file(dir.path(), "src/a.txt", None, None)?;
    assert_eq!(read.content, "line1\nline2\n");
    assert!(confine_path(dir.path(), "../outside.txt").is_err());
    assert!(confine_path(dir.path(), "/etc/passwd").is_err());
    Ok(())
}

#[tokio::test]
async fn gateway_mux_injects_headers_caches_jwt_and_retries_401() -> Result<()> {
    // Verify JWT exp extraction
    let exp_future = 1_900_000_000u64;
    let payload = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .encode(format!("{{\"exp\":{exp_future}}}"));
    let jwt = format!("Bearer header.{payload}.sig");
    assert_eq!(jwt_exp_secs(&jwt), Some(exp_future));

    // Mock upstream HTTP server that returns 401 for token "v1" and 200 for "v2".
    let upstream = TcpListener::bind("127.0.0.1:0").await?;
    let upstream_addr = upstream.local_addr()?;
    let server_task = tokio::spawn(async move {
        for _ in 0..4 {
            let Ok((mut sock, _)) = upstream.accept().await else {
                break;
            };
            let mut buf = [0u8; 4096];
            let n = sock.read(&mut buf).await.unwrap_or(0);
            let req_text = String::from_utf8_lossy(&buf[..n]).to_ascii_lowercase();
            let resp = if req_text.contains("proxy-authorization: bearer token-v2") {
                "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 11\r\n\r\n{\"ok\":true}"
            } else {
                "HTTP/1.1 401 Unauthorized\r\nContent-Length: 4\r\n\r\nauth"
            };
            let _ = sock.write_all(resp.as_bytes()).await;
            let _ = sock.shutdown().await;
        }
    });

    // Helper script that emits token-v1 first, then token-v2 on refresh.
    let tmp = TempDir::new()?;
    let counter_file = tmp.path().join("count");
    let script = tmp.path().join("auth.sh");
    std::fs::write(
        &script,
        format!(
            "#!/bin/sh\nif [ ! -f '{}' ]; then touch '{}'; echo 'Proxy-Authorization: Bearer token-v1'; else echo 'Proxy-Authorization: Bearer token-v2'; fi\n",
            counter_file.display(),
            counter_file.display()
        ),
    )?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&script, std::fs::Permissions::from_mode(0o755))?;
    }

    let mux = LocalGatewayMux::start(GatewayProfileConfig {
        llm_upstream: format!("http://{upstream_addr}"),
        mcp_upstream: None,
        header_command: Some(vec![script.to_string_lossy().into_owned()]),
        oidc: None,
        static_headers: Default::default(),
        ttl_secs: Some(60),
    })
    .await?;

    let resp = reqwest::get(format!("{}/v1/models", mux.local_base_url)).await?;
    assert_eq!(resp.status().as_u16(), 200);
    let body = resp.text().await?;
    assert_eq!(body, "{\"ok\":true}");

    server_task.abort();
    Ok(())
}

// Deterministic fake harness driver for orchestrator concurrency & handoff tests
struct FakeDriver {
    recorded: Arc<Mutex<Vec<TurnRequest>>>,
    gate: Arc<Notify>,
    started: Arc<Notify>,
    echo_steer: Arc<Mutex<bool>>,
    ask_approval: Arc<Mutex<bool>>,
    block_main: Arc<Mutex<bool>>,
}

impl FakeDriver {
    fn new() -> Self {
        Self {
            recorded: Arc::new(Mutex::new(Vec::new())),
            gate: Arc::new(Notify::new()),
            started: Arc::new(Notify::new()),
            echo_steer: Arc::new(Mutex::new(true)),
            ask_approval: Arc::new(Mutex::new(false)),
            block_main: Arc::new(Mutex::new(false)),
        }
    }
}

impl HarnessDriver for FakeDriver {
    fn run_turn<'a>(
        &'a self,
        req: TurnRequest,
        sink: Arc<dyn TurnSink>,
        mut steer_rx: mpsc::UnboundedReceiver<SteerCommand>,
        mut cancel_rx: watch::Receiver<bool>,
    ) -> BoxFuture<'a, Result<TurnOutcome>> {
        let recorded = self.recorded.clone();
        let gate = self.gate.clone();
        let started = self.started.clone();
        let echo_steer = *self.echo_steer.lock().unwrap();
        let ask_approval = *self.ask_approval.lock().unwrap();
        let block_main = *self.block_main.lock().unwrap();

        Box::pin(async move {
            recorded.lock().unwrap().push(req.clone());
            let sid = req
                .resume_session_id
                .clone()
                .unwrap_or_else(|| format!("sess-{}", req.harness.as_str()));
            sink.on_session_id(sid.clone());

            if req.aside {
                return Ok(TurnOutcome {
                    session_id: sid,
                    text: format!("ASIDE_ANSWER({})", req.harness.as_str()),
                    usage: None,
                    interrupted: false,
                });
            }

            if ask_approval {
                let allowed = sink
                    .request_approval(ApprovalPrompt {
                        kind: ApprovalKind::Command,
                        tool_name: "Bash".to_string(),
                        title: "Run git push".to_string(),
                        detail: "git push origin main".to_string(),
                        cwd: Some(req.cwd.to_string_lossy().into_owned()),
                    })
                    .await;
                let reply = if allowed { "APPROVED" } else { "DECLINED" };
                sink.on_delta(reply.to_string());
                return Ok(TurnOutcome {
                    session_id: sid,
                    text: reply.to_string(),
                    usage: None,
                    interrupted: false,
                });
            }

            started.notify_waiters();

            let mut steer_notes = Vec::new();
            if block_main {
                loop {
                    tokio::select! {
                        _ = cancel_rx.changed() => {
                            if *cancel_rx.borrow() {
                                return Ok(TurnOutcome {
                                    session_id: sid,
                                    text: "PARTIAL".to_string(),
                                    usage: None,
                                    interrupted: true,
                                });
                            }
                        }
                        Some(st) = steer_rx.recv() => {
                            if echo_steer {
                                sink.on_steer_delivered(st.id.clone());
                                steer_notes.push(st.text);
                            }
                        }
                        _ = gate.notified() => {
                            break;
                        }
                    }
                }
            }

            let reply = if steer_notes.is_empty() {
                format!("OK({})", req.harness.as_str())
            } else {
                format!(
                    "OK({}+steer:{})",
                    req.harness.as_str(),
                    steer_notes.join(",")
                )
            };
            sink.on_delta(reply.clone());
            Ok(TurnOutcome {
                session_id: sid,
                text: reply,
                usage: Some(TokenUsage {
                    input: 10,
                    output: 5,
                    cache_read: 0,
                    cache_write: 0,
                }),
                interrupted: false,
            })
        })
    }
}

fn test_config(data_dir: &Path, fake_bin: &Path) -> TrimarunConfig {
    let mut cfg = TrimarunConfig {
        data_dir: data_dir.to_path_buf(),
        ..Default::default()
    };
    for h in HarnessId::all() {
        cfg.profiles.entry(h).or_default().executable =
            Some(fake_bin.to_string_lossy().into_owned());
    }
    cfg
}

fn make_dummy_exec(dir: &Path) -> std::path::PathBuf {
    let p = dir.join("fake-harness");
    std::fs::write(&p, "#!/bin/sh\nexit 0\n").unwrap();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&p, std::fs::Permissions::from_mode(0o755)).unwrap();
    }
    p
}

#[tokio::test]
async fn orchestrator_mid_turn_controls_and_cross_harness_handoff() -> Result<()> {
    let repo = init_temp_git_repo();
    let data = TempDir::new()?;
    let bin = make_dummy_exec(data.path());
    let cfg = test_config(data.path(), &bin);
    let store = Store::open_in_memory()?;
    let (ev_tx, _) = broadcast::channel(256);
    let driver = Arc::new(FakeDriver::new());
    let orch = Orchestrator::with_driver(cfg, store.clone(), ev_tx, driver.clone());

    let thread = orch
        .create_thread(
            &repo.path().to_string_lossy(),
            Some("test".to_string()),
            Some(HarnessId::Claude),
            None,
            None,
            Some(PermissionMode::Workspace),
            false,
            None,
        )
        .await?;

    // 1. Start blocking main turn on Claude; concurrently run Steer + Queue + Aside (`btw`)!
    *driver.block_main.lock().unwrap() = true;
    let started_fut = driver.started.notified();
    orch.send_message(
        &thread.id,
        "Remember secret code ZEBRA-99".to_string(),
        MidTurnAction::Send,
    )
    .await?;
    started_fut.await;

    // Concurrent `btw` aside MUST complete while main turn is STILL running and NOT cancel it!
    let aside = orch
        .ask_aside(&thread.id, "what branch?".to_string(), None, None)
        .await?;
    tokio::time::sleep(Duration::from_millis(80)).await;
    let asides = store.list_asides(&thread.id)?;
    assert_eq!(asides.len(), 1);
    assert_eq!(asides[0].id, aside.id);
    assert_eq!(asides[0].status, AsideStatus::Complete);
    assert_eq!(asides[0].answer, "ASIDE_ANSWER(claude)");
    assert_eq!(
        store.get_thread(&thread.id)?.unwrap().status,
        ThreadStatus::Running
    );

    // Send live Steer (echoed by fake driver -> receipt becomes Delivered)
    let steer_p = orch
        .send_message(
            &thread.id,
            "also check tests".to_string(),
            MidTurnAction::Steer,
        )
        .await?
        .expect("steer pending");
    assert_eq!(steer_p.kind, PendingKind::Steer);

    // Send Queued follow-up (waits until Turn 1 finishes)
    let queue_p = orch
        .send_message(
            &thread.id,
            "second turn prompt".to_string(),
            MidTurnAction::Queue,
        )
        .await?
        .expect("queue pending");
    assert_eq!(queue_p.kind, PendingKind::Queue);

    tokio::time::sleep(Duration::from_millis(60)).await;
    // Release main turn 1 & allow queued turn 2 to complete immediately
    *driver.block_main.lock().unwrap() = false;
    driver.gate.notify_waiters();

    // Wait until thread becomes Idle after queued Turn 2 also completes
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(30)).await;
        if store.get_thread(&thread.id)?.unwrap().status == ThreadStatus::Idle
            && store.list_messages(&thread.id)?.len() >= 5
        {
            break;
        }
    }
    let msgs = store.list_messages(&thread.id)?;
    assert!(
        msgs.iter()
            .any(|m| m.content.contains("OK(claude+steer:also check tests)"))
    );
    assert!(msgs.iter().any(|m| m.content == "second turn prompt"));
    assert!(store.list_pending_inputs(&thread.id)?.is_empty());

    // 2. Test Stop: start blocking turn, queue a follow-up, then Stop -> queued follow-up MUST NOT run!
    *driver.block_main.lock().unwrap() = true;
    let s2 = driver.started.notified();
    orch.send_message(&thread.id, "long task".to_string(), MidTurnAction::Send)
        .await?;
    s2.await;
    orch.send_message(&thread.id, "hold me".to_string(), MidTurnAction::Queue)
        .await?;
    assert!(orch.stop_turn(&thread.id)?);
    for _ in 0..30 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if store.get_thread(&thread.id)?.unwrap().status == ThreadStatus::Idle {
            break;
        }
    }
    let still_queued = store.list_pending_inputs(&thread.id)?;
    assert_eq!(still_queued.len(), 1);
    assert_eq!(still_queued[0].text, "hold me");
    orch.cancel_pending(&thread.id, &still_queued[0].id)?;

    // 3. Switch harness Claude -> Codex -> verify structured handoff includes objective + git branch!
    *driver.block_main.lock().unwrap() = false;
    let (_switched, preview) = orch
        .switch_harness(&thread.id, HarnessId::Codex, None, None)
        .await?;
    assert!(preview.is_some());
    orch.send_message(
        &thread.id,
        "continue on codex".to_string(),
        MidTurnAction::Send,
    )
    .await?;
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if store.get_thread(&thread.id)?.unwrap().status == ThreadStatus::Idle
            && store
                .list_messages(&thread.id)?
                .iter()
                .any(|m| m.content == "OK(codex)")
        {
            break;
        }
    }
    let codex_req = driver
        .recorded
        .lock()
        .unwrap()
        .iter()
        .rev()
        .find(|r| r.harness == HarnessId::Codex && !r.aside)
        .cloned()
        .expect("codex request");
    assert!(codex_req.prompt.contains("ZEBRA-99"));
    assert!(codex_req.prompt.contains("Branch: main"));

    // 4. Switch Codex -> Agy (ACP) and verify handoff + native session persistence
    orch.switch_harness(&thread.id, HarnessId::Agy, None, None)
        .await?;
    orch.send_message(
        &thread.id,
        "continue on agy".to_string(),
        MidTurnAction::Send,
    )
    .await?;
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if store.get_thread(&thread.id)?.unwrap().status == ThreadStatus::Idle
            && store
                .list_messages(&thread.id)?
                .iter()
                .any(|m| m.content == "OK(agy)")
        {
            break;
        }
    }
    assert_eq!(store.list_native_sessions(&thread.id)?.len(), 3);

    // 5. Approval gating test
    *driver.ask_approval.lock().unwrap() = true;
    orch.send_message(&thread.id, "push it".to_string(), MidTurnAction::Send)
        .await?;
    let mut approval_id = None;
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if let Some(ap) = store
            .list_approvals(&thread.id)?
            .into_iter()
            .find(|a| a.status == ApprovalStatus::Pending)
        {
            approval_id = Some(ap.id);
            break;
        }
    }
    let aid = approval_id.expect("approval created");
    assert_eq!(
        store.get_thread(&thread.id)?.unwrap().status,
        ThreadStatus::WaitingApproval
    );
    orch.resolve_approval(&thread.id, &aid, true)?;
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if store.get_thread(&thread.id)?.unwrap().status == ThreadStatus::Idle {
            break;
        }
    }
    assert!(
        store
            .list_messages(&thread.id)?
            .iter()
            .any(|m| m.content == "APPROVED")
    );

    Ok(())
}

#[tokio::test]
async fn unix_socket_rpc_and_pty_terminal_roundtrip() -> Result<()> {
    let repo = init_temp_git_repo();
    let data = TempDir::new()?;
    let bin = make_dummy_exec(data.path());
    let cfg = test_config(data.path(), &bin);
    let sock = cfg.socket_path();

    let store = Store::open(&cfg.db_path())?;
    let (ev_tx, _) = broadcast::channel(256);
    let terminals = TerminalManager::new(ev_tx.clone());
    let orch = Orchestrator::with_driver(cfg, store, ev_tx, Arc::new(FakeDriver::new()));
    let server = DaemonServer::new(orch, terminals.clone());

    let sock_serve = sock.clone();
    let srv = tokio::spawn(async move {
        let _ = server.run_unix(&sock_serve).await;
    });

    // Wait for socket to bind
    let mut client = None;
    for _ in 0..30 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if let Ok(c) = DaemonClient::connect_unix(&sock).await {
            client = Some(c);
            break;
        }
    }
    let client = client.expect("connected to trimarund");
    let ping = client.call_raw(ClientRequest::Ping).await?;
    assert_eq!(ping["pong"], true);

    let term: TerminalInfo = client
        .call(ClientRequest::TerminalCreate {
            thread_id: None,
            cwd: Some(repo.path().to_string_lossy().into_owned()),
            cols: Some(80),
            rows: Some(24),
        })
        .await?;
    assert!(term.alive);

    client
        .call_raw(ClientRequest::TerminalWrite {
            terminal_id: term.id.clone(),
            data: "echo PTY_WORKS_OK\n".to_string(),
        })
        .await?;

    let mut saw_output = false;
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(50)).await;
        let sb = client
            .call_raw(ClientRequest::TerminalScrollback {
                terminal_id: term.id.clone(),
            })
            .await?;
        if sb["data"]
            .as_str()
            .is_some_and(|s| s.contains("PTY_WORKS_OK"))
        {
            saw_output = true;
            break;
        }
    }
    assert!(
        saw_output,
        "expected PTY scrollback to include echoed token"
    );

    let _ = client
        .call_raw(ClientRequest::TerminalKill {
            terminal_id: term.id,
        })
        .await?;
    terminals.kill_all();
    srv.abort();
    Ok(())
}

#[tokio::test]
async fn mobile_companion_enforces_256bit_token_streams_sse_and_dispatches_review_comments()
-> Result<()> {
    let repo = init_temp_git_repo();
    let data = TempDir::new()?;
    let bin = make_dummy_exec(data.path());
    let cfg = test_config(data.path(), &bin);
    let driver = Arc::new(FakeDriver::new());

    let store = Store::open(&cfg.db_path())?;
    let (ev_tx, _) = broadcast::channel(256);
    let terminals = TerminalManager::new(ev_tx.clone());
    let orch = Orchestrator::with_driver(cfg, store, ev_tx, driver.clone());
    let server = DaemonServer::new(orch, terminals.clone());

    // 1. Enable mobile companion on an ephemeral loopback port & verify QR/token
    let pair_val = server
        .dispatch(ClientRequest::MobilePairing {
            enable: true,
            rotate: false,
            port: Some(0),
            bind_addr: Some("127.0.0.1:0".to_string()),
        })
        .await?;
    let pair: trimarun_protocol::MobilePairingInfo = serde_json::from_value(pair_val)?;
    assert!(pair.enabled);
    assert!(pair.token.len() >= 43, "expected 256-bit base64url token");
    assert_eq!(pair.qr_modules.len(), pair.qr_size * pair.qr_size);
    assert!(!pair.qr_unicode.is_empty());

    let http = reqwest::Client::new();

    // 2. PWA shell + manifest are served without leaking the secret token
    let html = http.get(format!("{}/", pair.origin)).send().await?;
    assert_eq!(html.status(), 200);
    let html_body = html.text().await?;
    assert!(html_body.contains("Trimarun Mobile"));
    assert!(!html_body.contains(&pair.token));

    let manifest = http
        .get(format!("{}/manifest.webmanifest", pair.origin))
        .send()
        .await?;
    assert_eq!(manifest.status(), 200);

    // 3. Unauthenticated & wrong-token requests MUST fail with 401
    let no_auth = http
        .post(format!("{}/api/rpc", pair.origin))
        .json(&serde_json::json!({ "op": "status" }))
        .send()
        .await?;
    assert_eq!(no_auth.status(), 401);

    let bad_auth = http
        .post(format!("{}/api/rpc", pair.origin))
        .header("Authorization", "Bearer wrong-token")
        .json(&serde_json::json!({ "op": "status" }))
        .send()
        .await?;
    assert_eq!(bad_auth.status(), 401);

    let bad_sse = http
        .get(format!("{}/api/events?token=wrong", pair.origin))
        .send()
        .await?;
    assert_eq!(bad_sse.status(), 401);

    // 4. Pairing management over mobile HTTP itself is rejected (403 local-only)
    let forbidden_pair = http
        .post(format!("{}/api/rpc", pair.origin))
        .header("Authorization", format!("Bearer {}", pair.token))
        .json(&serde_json::json!({ "op": "mobile_pairing", "enable": true, "rotate": true }))
        .send()
        .await?;
    assert_eq!(forbidden_pair.status(), 403);

    // 5. Authenticated RPC creates a thread & dispatches structured inline diff review comments
    let create_res: serde_json::Value = http
        .post(format!("{}/api/rpc", pair.origin))
        .header("Authorization", format!("Bearer {}", pair.token))
        .json(&serde_json::json!({
            "op": "create_thread",
            "root_path": repo.path().to_string_lossy(),
            "title": "Mobile review thread",
            "harness": "claude"
        }))
        .send()
        .await?
        .json()
        .await?;
    assert_eq!(create_res["ok"], true);
    let thread_id = create_res["result"]["id"].as_str().unwrap().to_string();

    let review_res: serde_json::Value = http
        .post(format!("{}/api/rpc", pair.origin))
        .header("Authorization", format!("Bearer {}", pair.token))
        .json(&serde_json::json!({
            "op": "dispatch_review_comments",
            "thread_id": thread_id,
            "comments": [
                {
                    "id": "c1",
                    "path": "src/lib.rs",
                    "line_number": 42,
                    "side": "new",
                    "hunk_header": "@@ -40,4 +40,6 @@",
                    "line_text": "let x = unwrap();",
                    "comment": "Return a Result instead of unwrapping"
                },
                {
                    "id": "c2",
                    "path": "src/main.rs",
                    "line_number": 12,
                    "side": "old",
                    "hunk_header": "@@ -10,3 +10,3 @@",
                    "line_text": "println!(\"debug\");",
                    "comment": "Remove leftover debug print"
                }
            ]
        }))
        .send()
        .await?
        .json()
        .await?;
    assert_eq!(review_res["ok"], true);
    assert_eq!(review_res["result"]["count"], 2);

    // Wait for FakeDriver to record the structured prompt
    for _ in 0..30 {
        tokio::time::sleep(Duration::from_millis(25)).await;
        if !driver.recorded.lock().unwrap().is_empty() {
            break;
        }
    }
    let prompt = driver.recorded.lock().unwrap()[0].prompt.clone();
    assert!(prompt.contains("`src/lib.rs:42` (new)"));
    assert!(prompt.contains("Return a Result instead of unwrapping"));
    assert!(prompt.contains("`src/main.rs:12` (old)"));
    assert!(prompt.contains("Remove leftover debug print"));

    // 6. Rotating the token immediately revokes the old token & accepts the new one
    let rot_val = server
        .dispatch(ClientRequest::MobilePairing {
            enable: true,
            rotate: true,
            port: None,
            bind_addr: None,
        })
        .await?;
    let rotated: trimarun_protocol::MobilePairingInfo = serde_json::from_value(rot_val)?;
    assert_ne!(rotated.token, pair.token);

    let revoked = http
        .post(format!("{}/api/rpc", pair.origin))
        .header("Authorization", format!("Bearer {}", pair.token))
        .json(&serde_json::json!({ "op": "status" }))
        .send()
        .await?;
    assert_eq!(revoked.status(), 401);

    let accepted = http
        .post(format!("{}/api/rpc", pair.origin))
        .header("Authorization", format!("Bearer {}", rotated.token))
        .json(&serde_json::json!({ "op": "status" }))
        .send()
        .await?;
    assert_eq!(accepted.status(), 200);

    // 7. Live SSE stream delivers daemon events using the rotated token
    let mut sse_resp = http
        .get(format!(
            "{}/api/events?token={}",
            pair.origin, rotated.token
        ))
        .send()
        .await?;
    assert_eq!(sse_resp.status(), 200);

    // Emit an event after SSE connects
    let _ = server
        .dispatch(ClientRequest::UpdateThread {
            thread_id: thread_id.clone(),
            title: Some("Renamed via SSE test".to_string()),
            model: None,
            effort: None,
            mode: None,
        })
        .await?;

    let mut received = String::new();
    let deadline = tokio::time::Instant::now() + Duration::from_secs(3);
    while tokio::time::Instant::now() < deadline {
        if let Ok(Some(chunk)) =
            tokio::time::timeout(Duration::from_millis(400), sse_resp.chunk()).await?
        {
            received.push_str(&String::from_utf8_lossy(&chunk));
            if received.contains("Renamed via SSE test") {
                break;
            }
        }
    }
    assert!(
        received.contains("Renamed via SSE test"),
        "expected SSE stream to deliver ThreadUpdated event, got: {received}"
    );

    server.mobile.stop().await;
    terminals.kill_all();
    Ok(())
}
