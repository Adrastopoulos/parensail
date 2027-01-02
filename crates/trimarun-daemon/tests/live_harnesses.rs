use std::time::Duration;

use anyhow::Result;
use tempfile::TempDir;
use tokio::sync::broadcast;
use trimarun_daemon::config::TrimarunConfig;
use trimarun_daemon::orchestrator::Orchestrator;
use trimarun_daemon::storage::Store;
use trimarun_protocol::{AsideStatus, HarnessId, MidTurnAction, PermissionMode, ThreadStatus};

fn init_temp_repo() -> TempDir {
    let dir = TempDir::new().expect("tempdir");
    for args in [
        &["init", "-b", "main"][..],
        &["config", "user.name", "Test"],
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
    std::fs::write(dir.path().join("README.md"), "Live verification repo.\n").unwrap();
    for args in [&["add", "README.md"][..], &["commit", "-m", "init"]] {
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

async fn wait_idle(store: &Store, thread_id: &str, timeout_secs: u64) -> Result<()> {
    let deadline = tokio::time::Instant::now() + Duration::from_secs(timeout_secs);
    loop {
        tokio::time::sleep(Duration::from_millis(250)).await;
        let t = store.get_thread(thread_id)?.unwrap();
        if matches!(t.status, ThreadStatus::Idle | ThreadStatus::Error) {
            return Ok(());
        }
        if tokio::time::Instant::now() > deadline {
            anyhow::bail!("timed out waiting for thread {thread_id} to become idle");
        }
    }
}

/// Live, non-mocked integration test driving all three real installed harnesses:
///   1. Claude Code (`claude`) via local gateway (`http://127.0.0.1:8785`)
///   2. OpenAI Codex (`codex app-server`) via local gateway (`http://127.0.0.1:8785/v1`)
///   3. Antigravity (`agy acp`) via ACP v1
/// Verifies: turn execution, concurrent read-only `btw` aside, 3-way lossless cross-harness
/// handoff (`Claude -> Codex -> Agy`), and exact native `session_id` resume back on Claude.
#[tokio::test]
async fn live_three_harness_roundtrip_and_handoff() -> Result<()> {
    if std::env::var("TRIMARUN_LIVE_TESTS").ok().as_deref() != Some("1") {
        eprintln!("Skipping live harness test (set TRIMARUN_LIVE_TESTS=1 to run).");
        return Ok(());
    }

    let repo = init_temp_repo();
    let data = TempDir::new()?;

    let mut cfg = TrimarunConfig {
        data_dir: data.path().to_path_buf(),
        ..Default::default()
    };
    cfg.profiles.entry(HarnessId::Claude).or_default().base_url = Some(
        std::env::var("TRIMARUN_LIVE_CLAUDE_BASE_URL")
            .unwrap_or_else(|_| "http://127.0.0.1:8785".to_string()),
    );
    cfg.profiles.entry(HarnessId::Codex).or_default().base_url = Some(
        std::env::var("TRIMARUN_LIVE_CODEX_BASE_URL")
            .unwrap_or_else(|_| "http://127.0.0.1:8785/v1/codex".to_string()),
    );
    let codex_model =
        std::env::var("TRIMARUN_LIVE_CODEX_MODEL").unwrap_or_else(|_| "gpt-6.1-sol".to_string());
    cfg.profiles.entry(HarnessId::Codex).or_default().model = Some(codex_model.clone());

    let store = Store::open(&cfg.db_path())?;
    let (ev_tx, _) = broadcast::channel(512);
    let orch = Orchestrator::new(cfg, store.clone(), ev_tx);

    let thread = orch
        .create_thread(
            &repo.path().to_string_lossy(),
            Some("Live 3-harness test".to_string()),
            Some(HarnessId::Claude),
            None,
            None,
            Some(PermissionMode::Workspace),
            false,
            None,
        )
        .await?;

    // 1. Turn 1 on Claude Code
    orch.send_message(
        &thread.id,
        "Remember this exact deployment codename: COBALT-4719. Reply concisely confirming it."
            .to_string(),
        MidTurnAction::Send,
    )
    .await?;
    wait_idle(&store, &thread.id, 90).await?;

    let msgs1 = store.list_messages(&thread.id)?;
    let claude_reply = msgs1.last().expect("claude reply");
    println!("[LIVE CLAUDE 1]: {}", claude_reply.content);
    assert!(
        claude_reply.content.contains("COBALT-4719"),
        "expected Claude to confirm codename, got: {}",
        claude_reply.content
    );
    let claude_session = store
        .get_native_session(&thread.id, HarnessId::Claude)?
        .expect("claude native session saved");
    assert!(!claude_session.native_session_id.is_empty());

    // 2. Concurrent read-only `btw` aside on Claude
    let aside = orch
        .ask_aside(
            &thread.id,
            "What deployment codename was mentioned? Reply with just the codename.".to_string(),
            Some(HarnessId::Claude),
            None,
        )
        .await?;
    let mut aside_done = None;
    for _ in 0..180 {
        tokio::time::sleep(Duration::from_millis(300)).await;
        if let Some(a) = store
            .list_asides(&thread.id)?
            .into_iter()
            .find(|a| a.id == aside.id && a.status != AsideStatus::Running)
        {
            aside_done = Some(a);
            break;
        }
    }
    let aside_done = aside_done.expect("aside finished");
    println!(
        "[LIVE BTW ASIDE]: {:?} -> {}",
        aside_done.status, aside_done.answer
    );
    assert_eq!(aside_done.status, AsideStatus::Complete);
    assert!(aside_done.answer.contains("COBALT-4719"));

    // 3. Switch Claude -> Codex (`codex app-server`) and verify lossless handoff
    let (_t, preview) = orch
        .switch_harness(&thread.id, HarnessId::Codex, Some(codex_model), None)
        .await?;
    assert!(preview.is_some());

    orch.send_message(
        &thread.id,
        "What deployment codename was recorded earlier in this thread? Reply with just the codename."
            .to_string(),
        MidTurnAction::Send,
    )
    .await?;
    wait_idle(&store, &thread.id, 90).await?;

    let msgs2 = store.list_messages(&thread.id)?;
    let codex_reply = msgs2.last().expect("codex reply");
    println!("[LIVE CODEX HANDOFF]: {}", codex_reply.content);
    assert!(
        codex_reply.content.contains("COBALT-4719"),
        "expected Codex to preserve codename via handoff, got: {}",
        codex_reply.content
    );
    let codex_session = store
        .get_native_session(&thread.id, HarnessId::Codex)?
        .expect("codex native session saved");
    assert!(!codex_session.native_session_id.is_empty());

    // 4. Switch Codex -> Antigravity (`agy acp`) and verify 3-way handoff
    orch.switch_harness(&thread.id, HarnessId::Agy, None, None)
        .await?;
    orch.send_message(
        &thread.id,
        "What deployment codename was recorded earlier in this thread? Reply with just the codename."
            .to_string(),
        MidTurnAction::Send,
    )
    .await?;
    wait_idle(&store, &thread.id, 90).await?;

    let msgs3 = store.list_messages(&thread.id)?;
    let agy_reply = msgs3.last().expect("agy reply");
    println!("[LIVE AGY ACP HANDOFF]: {}", agy_reply.content);
    assert!(
        agy_reply.content.contains("COBALT-4719"),
        "expected Antigravity (ACP) to preserve codename via handoff, got: {}",
        agy_reply.content
    );

    // 5. Switch back to Claude Code and verify exact native session_id resume!
    orch.switch_harness(&thread.id, HarnessId::Claude, None, None)
        .await?;
    orch.send_message(
        &thread.id,
        "Confirm we resumed the thread and repeat the codename once more.".to_string(),
        MidTurnAction::Send,
    )
    .await?;
    wait_idle(&store, &thread.id, 90).await?;

    let claude_session_after = store
        .get_native_session(&thread.id, HarnessId::Claude)?
        .expect("claude session still present");
    assert_eq!(
        claude_session_after.native_session_id, claude_session.native_session_id,
        "expected Claude to resume the exact same native session ID"
    );
    let msgs4 = store.list_messages(&thread.id)?;
    let resumed_reply = msgs4.last().expect("resumed claude reply");
    println!("[LIVE CLAUDE RESUME]: {}", resumed_reply.content);
    assert!(resumed_reply.content.contains("COBALT-4719"));

    Ok(())
}
