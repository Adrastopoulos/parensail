use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};
use tokio::sync::{mpsc, watch};
use trimarun_protocol::{PermissionMode, TokenUsage};
use uuid::Uuid;

use super::claude_events::{ClaudeSessionState, handle_claude_message};
use super::driver::{SteerCommand, TurnOutcome, TurnRequest, TurnSink};
use super::process_group::{spawn_in_process_group, terminate_process_group};

const WITHHELD_TOOLS: &str = "AskUserQuestion,EnterPlanMode,ExitPlanMode,EnterWorktree,ExitWorktree,CronCreate,CronDelete,CronList,ScheduleWakeup,Monitor,Workflow,ListAgents,SendMessage,SendUserFile,PushNotification,RemoteTrigger,Artifact";

pub(crate) fn is_strict(req: &TurnRequest) -> bool {
    req.aside || req.mode == PermissionMode::ReadOnly
}

pub(crate) fn is_silent(req: &TurnRequest) -> bool {
    is_strict(req) || req.mode == PermissionMode::Auto
}

fn build_claude_launch(req: &TurnRequest) -> (Vec<String>, HashMap<String, String>) {
    let strict = is_strict(req);
    let silent = is_silent(req);

    let perm_mode = if strict {
        "dontAsk"
    } else if matches!(req.mode, PermissionMode::Ask | PermissionMode::Symbolic) {
        "default"
    } else {
        "acceptEdits"
    };

    let tools = if req.aside {
        ""
    } else if req.mode == PermissionMode::ReadOnly {
        "Read,Grep,Glob,Bash,Agent"
    } else {
        "default"
    };

    let mut args = vec![
        "--output-format".to_string(),
        "stream-json".to_string(),
        "--verbose".to_string(),
        "--input-format".to_string(),
        "stream-json".to_string(),
        "--include-partial-messages".to_string(),
        "--replay-user-messages".to_string(),
        "--setting-sources".to_string(),
        String::new(),
        "--strict-mcp-config".to_string(),
        "--await-initialize".to_string(),
        "--initialize-fields".to_string(),
        "settings".to_string(),
        "--permission-mode".to_string(),
        perm_mode.to_string(),
        "--permission-prompts".to_string(),
        if silent { "none" } else { "host" }.to_string(),
        "--tools".to_string(),
        tools.to_string(),
        "--disallowedTools".to_string(),
        WITHHELD_TOOLS.to_string(),
    ];

    if !silent {
        args.push("--permission-prompt-tool=stdio".to_string());
    }
    if req.model != "default" && !req.model.is_empty() {
        args.push("--model".to_string());
        args.push(req.model.clone());
    }
    if let Some(effort) = req.effort {
        args.push("--effort".to_string());
        args.push(effort.as_str().to_string());
    }
    if let Some(ref resume_id) = req.resume_session_id {
        args.push("--resume".to_string());
        args.push(resume_id.clone());
        if req.aside {
            args.push("--fork-session".to_string());
        }
    }
    if req.aside {
        args.push("--no-session-persistence".to_string());
    }

    let mut env = HashMap::new();
    for (k, v) in [
        ("CLAUDE_BASH_MAINTAIN_PROJECT_WORKING_DIR", "1"),
        ("CLAUDE_CODE_DISABLE_BACKGROUND_TASKS", "1"),
        ("CLAUDE_CODE_DISABLE_CRON", "1"),
        ("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC", "1"),
        ("CLAUDE_CODE_STARTUP_FAILURE_RESULTS", "1"),
        ("CLAUDE_CODE_SUBPROCESS_ENV_SCRUB", "1"),
        ("DISABLE_AUTOUPDATER", "1"),
        ("ENABLE_CLAUDEAI_MCP_SERVERS", "false"),
    ] {
        env.insert(k.to_string(), v.to_string());
    }

    if let Some(ref base_url) = req.base_url {
        let stripped = base_url
            .trim_end_matches('/')
            .strip_suffix("/v1")
            .unwrap_or(base_url.trim_end_matches('/'));
        env.insert("ANTHROPIC_BASE_URL".to_string(), stripped.to_string());
        env.insert(
            "CLAUDE_CONFIG_DIR".to_string(),
            req.agent_home.to_string_lossy().into_owned(),
        );
        env.insert(
            "ANTHROPIC_AUTH_TOKEN".to_string(),
            req.api_key
                .clone()
                .unwrap_or_else(|| Uuid::new_v4().to_string()),
        );
    } else if let Some(ref key) = req.api_key {
        env.insert("ANTHROPIC_AUTH_TOKEN".to_string(), key.clone());
    }

    if is_strict(req) {
        env.insert(
            "CLAUDE_CODE_DISABLE_AUTO_MEMORY".to_string(),
            "1".to_string(),
        );
    }

    (args, env)
}

pub(crate) async fn write_json_line(
    stdin: &mut tokio::process::ChildStdin,
    msg: &Value,
) -> Result<()> {
    let mut line = serde_json::to_string(msg)?;
    line.push('\n');
    stdin.write_all(line.as_bytes()).await?;
    stdin.flush().await?;
    Ok(())
}

pub async fn run_turn(
    req: TurnRequest,
    sink: Arc<dyn TurnSink>,
    mut steer_rx: mpsc::UnboundedReceiver<SteerCommand>,
    mut cancel_rx: watch::Receiver<bool>,
) -> Result<TurnOutcome> {
    let (args, env) = build_claude_launch(&req);
    let mut child = spawn_in_process_group(
        &req.executable.to_string_lossy(),
        &args,
        &req.cwd,
        &req.agent_home,
        &env,
    )?;

    let mut stdin = child
        .stdin
        .take()
        .ok_or_else(|| anyhow!("claude stdin unavailable"))?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| anyhow!("claude stdout unavailable"))?;
    let mut lines = BufReader::new(stdout).lines();

    let result = run_claude_session(
        &req,
        &sink,
        &mut stdin,
        &mut lines,
        &mut steer_rx,
        &mut cancel_rx,
    )
    .await;

    terminate_process_group(&mut child).await;
    result
}

async fn run_claude_session(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    steer_rx: &mut mpsc::UnboundedReceiver<SteerCommand>,
    cancel_rx: &mut watch::Receiver<bool>,
) -> Result<TurnOutcome> {
    let init_id = Uuid::new_v4().to_string();
    let mut settings = json!({ "disableWorkflows": true });
    if !is_strict(req) && req.mode != PermissionMode::Auto {
        settings["permissions"] = json!({ "ask": ["Bash"] });
    }
    if !req.aside {
        let mut sandbox = json!({
            "enabled": true,
            "autoAllowBashIfSandboxed": matches!(req.mode, PermissionMode::Workspace | PermissionMode::Auto),
            "allowUnsandboxedCommands": !is_silent(req),
            "credentials": { "envVars": [{ "name": "ANTHROPIC_AUTH_TOKEN", "mode": "deny" }] }
        });
        if req.mode == PermissionMode::ReadOnly {
            sandbox["filesystem"] = json!({ "denyWrite": [req.cwd.to_string_lossy()] });
        }
        settings["sandbox"] = sandbox;
    }

    let mut init_payload = json!({ "subtype": "initialize", "settings": settings });
    if let Some(ref instr) = req.instructions
        && !instr.trim().is_empty()
    {
        init_payload["appendSystemPrompt"] = json!(instr);
    }

    write_json_line(
        stdin,
        &json!({
            "type": "control_request",
            "request_id": init_id,
            "request": init_payload
        }),
    )
    .await?;

    while let Some(line) = lines.next_line().await? {
        if line.trim().is_empty() {
            continue;
        }
        let Ok(msg) = serde_json::from_str::<Value>(&line) else {
            continue;
        };
        if msg.get("type").and_then(Value::as_str) == Some("control_response")
            && msg.pointer("/response/request_id").and_then(Value::as_str) == Some(init_id.as_str())
        {
            if msg.pointer("/response/subtype").and_then(Value::as_str) == Some("error") {
                let err = msg
                    .pointer("/response/error")
                    .and_then(Value::as_str)
                    .unwrap_or("Claude Code initialization failed");
                return Err(anyhow!("{err}"));
            }
            break;
        }
    }

    write_json_line(
        stdin,
        &json!({
            "type": "user",
            "uuid": Uuid::new_v4().to_string(),
            "parent_tool_use_id": null,
            "message": { "role": "user", "content": req.prompt }
        }),
    )
    .await?;

    let mut st = ClaudeSessionState {
        session_id: req.resume_session_id.clone().unwrap_or_default(),
        answer: String::new(),
        streamed_msg_ids: HashSet::new(),
        waiting_steers: HashSet::new(),
        tool_titles: HashMap::new(),
        total_usage: TokenUsage::default(),
        has_usage: false,
    };

    loop {
        tokio::select! {
            _ = cancel_rx.changed() => {
                if *cancel_rx.borrow() {
                    let _ = write_json_line(stdin, &json!({
                        "type": "control_request",
                        "request_id": Uuid::new_v4().to_string(),
                        "request": { "subtype": "interrupt", "cancel_queued": true }
                    })).await;
                    return Ok(TurnOutcome {
                        session_id: st.session_id,
                        text: st.answer,
                        usage: if st.has_usage { Some(st.total_usage) } else { None },
                        interrupted: true,
                    });
                }
            }
            Some(steer) = steer_rx.recv() => {
                st.waiting_steers.insert(steer.id.clone());
                let _ = write_json_line(stdin, &json!({
                    "type": "user",
                    "uuid": steer.id,
                    "parent_tool_use_id": null,
                    "priority": "next",
                    "message": { "role": "user", "content": steer.text }
                })).await;
            }
            line_res = lines.next_line() => {
                let Some(line) = line_res? else {
                    return Err(anyhow!("Claude Code exited before finishing the turn"));
                };
                if line.trim().is_empty() {
                    continue;
                }
                let Ok(msg) = serde_json::from_str::<Value>(&line) else {
                    continue;
                };
                if let Some(outcome) = handle_claude_message(&msg, req, sink, stdin, &mut st).await? {
                    return Ok(outcome);
                }
            }
        }
    }
}
