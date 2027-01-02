use anyhow::Result;
use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{
    ApprovalStatus, ClientRequest, HarnessId, MidTurnAction, SymbolicEvalResult, ThreadStatus,
};

use super::state::{PaneFocus, RightPane, TuiState, refresh_selected};

/// Returns `Ok(true)` when the user requests quitting the TUI.
pub async fn handle_key(
    client: &DaemonClient,
    state: &mut TuiState,
    key: KeyEvent,
) -> Result<bool> {
    if key.modifiers.contains(KeyModifiers::CONTROL) && key.code == KeyCode::Char('q') {
        return Ok(true);
    }

    if key.modifiers.contains(KeyModifiers::CONTROL) && key.code == KeyCode::Char('d') {
        state.right_pane = if state.right_pane == RightPane::Diff {
            RightPane::Hidden
        } else {
            RightPane::Diff
        };
        refresh_selected(client, state).await;
        return Ok(false);
    }

    if key.modifiers.contains(KeyModifiers::CONTROL) && key.code == KeyCode::Char('l') {
        state.right_pane = if state.right_pane == RightPane::Symbolic {
            RightPane::Hidden
        } else {
            RightPane::Symbolic
        };
        refresh_selected(client, state).await;
        return Ok(false);
    }

    if key.modifiers.contains(KeyModifiers::CONTROL) && key.code == KeyCode::Char('r') {
        state.cycle_diff_scope();
        state.status_line = format!("Diff scope: {}", state.diff_scope.label());
        refresh_selected(client, state).await;
        return Ok(false);
    }

    if key.code == KeyCode::F(2) {
        if let Some(t) = state.selected_thread().cloned() {
            let next = match t.harness {
                HarnessId::Claude => HarnessId::Codex,
                HarnessId::Codex => HarnessId::Agy,
                HarnessId::Agy => HarnessId::Claude,
            };
            match client
                .call_raw(ClientRequest::SwitchHarness {
                    thread_id: t.id,
                    harness: next,
                    model: None,
                    effort: None,
                })
                .await
            {
                Ok(_) => {
                    state.status_line = format!("Switched to {}", next.title());
                    refresh_selected(client, state).await;
                }
                Err(e) => state.status_line = format!("Switch failed: {e}"),
            }
        }
        return Ok(false);
    }

    if key.code == KeyCode::Tab {
        state.focus = match state.focus {
            PaneFocus::Threads => PaneFocus::Composer,
            PaneFocus::Composer => match state.right_pane {
                RightPane::Diff => PaneFocus::Diff,
                RightPane::Symbolic => PaneFocus::Symbolic,
                RightPane::Hidden => PaneFocus::Threads,
            },
            PaneFocus::Diff | PaneFocus::Symbolic => PaneFocus::Threads,
        };
        return Ok(false);
    }

    if key.code == KeyCode::Esc {
        if let Some(tid) = state.selected_thread_id() {
            let _ = client
                .call_raw(ClientRequest::StopTurn { thread_id: tid })
                .await;
            state.status_line = "Stopped active turn".to_string();
        }
        return Ok(false);
    }

    // Quick approval resolution when waiting
    if state.input.is_empty()
        && let Some(ref snap) = state.snapshot
        && let Some(pending_ap) = snap
            .approvals
            .iter()
            .find(|a| a.status == ApprovalStatus::Pending)
            .cloned()
    {
        if key.code == KeyCode::Char('y') {
            let _ = client
                .call_raw(ClientRequest::ResolveApproval {
                    thread_id: pending_ap.thread_id,
                    approval_id: pending_ap.id,
                    allow: true,
                })
                .await;
            state.status_line = "Approved".to_string();
            return Ok(false);
        }
        if key.code == KeyCode::Char('n') {
            let _ = client
                .call_raw(ClientRequest::ResolveApproval {
                    thread_id: pending_ap.thread_id,
                    approval_id: pending_ap.id,
                    allow: false,
                })
                .await;
            state.status_line = "Declined".to_string();
            return Ok(false);
        }
    }

    if state.focus == PaneFocus::Threads {
        match key.code {
            KeyCode::Up | KeyCode::Char('k') => {
                state.selected_idx = state.selected_idx.saturating_sub(1);
                refresh_selected(client, state).await;
            }
            KeyCode::Down | KeyCode::Char('j') => {
                if state.selected_idx + 1 < state.threads.len() {
                    state.selected_idx += 1;
                    refresh_selected(client, state).await;
                }
            }
            KeyCode::Enter => state.focus = PaneFocus::Composer,
            _ => {}
        }
        return Ok(false);
    }

    // Composer input & live Scheme evaluation
    match key.code {
        KeyCode::Char('s') if key.modifiers.contains(KeyModifiers::CONTROL) => {
            dispatch_input(client, state, MidTurnAction::Steer).await;
        }
        KeyCode::Enter => {
            let running = state.selected_thread().is_some_and(|t| {
                matches!(
                    t.status,
                    ThreadStatus::Running | ThreadStatus::WaitingApproval
                )
            });
            let action = if running {
                MidTurnAction::Queue
            } else {
                MidTurnAction::Send
            };
            dispatch_input(client, state, action).await;
        }
        KeyCode::Backspace => {
            state.input.pop();
        }
        KeyCode::Char(c) => state.input.push(c),
        KeyCode::PageUp => state.scroll_offset = state.scroll_offset.saturating_add(5),
        KeyCode::PageDown => state.scroll_offset = state.scroll_offset.saturating_sub(5),
        _ => {}
    }
    Ok(false)
}

async fn dispatch_input(client: &DaemonClient, state: &mut TuiState, action: MidTurnAction) {
    let text = state.input.trim().to_string();
    if text.is_empty() {
        return;
    }
    state.input.clear();

    // Inline homoiconic Scheme evaluation: `(...)` or `:eval ...`
    if text.starts_with('(') || text.starts_with(":eval ") {
        let code = text.strip_prefix(":eval ").unwrap_or(&text).to_string();
        match client
            .call::<SymbolicEvalResult>(ClientRequest::SymbolicEval {
                code,
                stage_only: false,
                exercise: None,
            })
            .await
        {
            Ok(res) => {
                state.status_line = format!("eval (gen {}): {}", res.generation, res.value);
                refresh_selected(client, state).await;
            }
            Err(err) => state.status_line = format!("eval fault: {err}"),
        }
        return;
    }

    let Some(tid) = state.selected_thread_id() else {
        return;
    };

    if let Some(q) = text
        .strip_prefix("btw ")
        .or_else(|| text.strip_prefix("btw, "))
    {
        match client
            .call_raw(ClientRequest::AskAside {
                thread_id: tid,
                question: q.trim().to_string(),
                harness: None,
                model: None,
            })
            .await
        {
            Ok(_) => {
                state.show_asides = true;
                state.status_line = "Side question dispatched".to_string();
            }
            Err(err) => state.status_line = format!("Aside error: {err}"),
        }
        return;
    }

    match client
        .call_raw(ClientRequest::SendMessage {
            thread_id: tid,
            text,
            action,
        })
        .await
    {
        Ok(_) => state.status_line = format!("Dispatched ({action:?})"),
        Err(err) => state.status_line = format!("Send failed: {err}"),
    }
}
