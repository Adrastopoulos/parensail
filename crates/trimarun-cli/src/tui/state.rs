use trimarun_daemon::client::DaemonClient;
use trimarun_protocol::{
    ClientRequest, DaemonEvent, DiffResult, DiffScope, SymbolicSnapshot, Thread, ThreadSnapshot,
};

#[derive(PartialEq, Eq, Clone, Copy)]
pub enum PaneFocus {
    Threads,
    Composer,
    Diff,
    Symbolic,
}

#[derive(PartialEq, Eq, Clone, Copy)]
pub enum RightPane {
    Hidden,
    Diff,
    Symbolic,
}

pub struct TuiState {
    pub threads: Vec<Thread>,
    pub selected_idx: usize,
    pub snapshot: Option<ThreadSnapshot>,
    pub diff: Option<DiffResult>,
    pub diff_scope: DiffScope,
    pub symbolic: Option<SymbolicSnapshot>,
    pub right_pane: RightPane,
    pub show_asides: bool,
    pub focus: PaneFocus,
    pub input: String,
    pub status_line: String,
    pub scroll_offset: u16,
}

impl TuiState {
    pub fn new() -> Self {
        Self {
            threads: Vec::new(),
            selected_idx: 0,
            snapshot: None,
            diff: None,
            diff_scope: DiffScope::Uncommitted,
            symbolic: None,
            right_pane: RightPane::Hidden,
            show_asides: false,
            focus: PaneFocus::Composer,
            input: String::new(),
            status_line: "Enter: Send/Queue · Ctrl+S: Steer · `(expr)`: Eval · `btw ...`: Aside · Ctrl+D: Diff · Ctrl+L: Symbolic · F2: Harness · Ctrl+Q: Quit".to_string(),
            scroll_offset: 0,
        }
    }

    pub fn selected_thread(&self) -> Option<&Thread> {
        self.threads.get(self.selected_idx)
    }

    pub fn selected_thread_id(&self) -> Option<String> {
        self.selected_thread().map(|t| t.id.clone())
    }

    pub fn cycle_diff_scope(&mut self) {
        self.diff_scope = match self.diff_scope {
            DiffScope::LatestTurn => DiffScope::Uncommitted,
            DiffScope::Uncommitted => DiffScope::AgainstBase,
            DiffScope::AgainstBase | DiffScope::Commit(_) => DiffScope::LatestTurn,
        };
    }
}

pub async fn refresh_selected(client: &DaemonClient, state: &mut TuiState) {
    if let Ok(sym) = client
        .call::<SymbolicSnapshot>(ClientRequest::SymbolicSnapshot)
        .await
    {
        state.symbolic = Some(sym);
    }
    let Some(tid) = state.selected_thread_id() else {
        state.snapshot = None;
        state.diff = None;
        return;
    };
    if let Ok(snap) = client
        .call::<ThreadSnapshot>(ClientRequest::GetThread {
            thread_id: tid.clone(),
        })
        .await
    {
        state.snapshot = Some(snap);
    }
    if let Ok(diff) = client
        .call::<DiffResult>(ClientRequest::GitDiff {
            thread_id: tid,
            path: None,
            scope: Some(state.diff_scope.clone()),
        })
        .await
    {
        state.diff = Some(diff);
    }
}

pub fn apply_event(state: &mut TuiState, ev: DaemonEvent) {
    match ev {
        DaemonEvent::ThreadUpdated { thread } => {
            if let Some(existing) = state.threads.iter_mut().find(|t| t.id == thread.id) {
                *existing = thread.clone();
            } else {
                state.threads.insert(0, thread.clone());
            }
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == thread.id
            {
                snap.thread = thread;
            }
        }
        DaemonEvent::ThreadDeleted { thread_id } => {
            state.threads.retain(|t| t.id != thread_id);
            if state.selected_idx >= state.threads.len() {
                state.selected_idx = state.threads.len().saturating_sub(1);
            }
        }
        DaemonEvent::MessageCreated { message } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == message.thread_id
                && !snap.messages.iter().any(|m| m.id == message.id)
            {
                snap.messages.push(message);
            }
        }
        DaemonEvent::MessageDelta {
            thread_id,
            message_id,
            delta,
        } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == thread_id
                && let Some(msg) = snap.messages.iter_mut().find(|m| m.id == message_id)
            {
                msg.content.push_str(&delta);
            }
        }
        DaemonEvent::MessageUpdated { message } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == message.thread_id
                && let Some(m) = snap.messages.iter_mut().find(|x| x.id == message.id)
            {
                *m = message;
            }
        }
        DaemonEvent::ToolUpdated { tool_call } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == tool_call.thread_id
            {
                if let Some(existing) = snap.tool_calls.iter_mut().find(|t| t.id == tool_call.id) {
                    *existing = tool_call;
                } else {
                    snap.tool_calls.push(tool_call);
                }
            }
        }
        DaemonEvent::ApprovalCreated { approval } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == approval.thread_id
            {
                snap.approvals.push(approval);
            }
        }
        DaemonEvent::ApprovalResolved { approval } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == approval.thread_id
                && let Some(existing) = snap.approvals.iter_mut().find(|a| a.id == approval.id)
            {
                *existing = approval;
            }
        }
        DaemonEvent::PendingUpdated {
            thread_id,
            pending_inputs,
        } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == thread_id
            {
                snap.pending_inputs = pending_inputs;
            }
        }
        DaemonEvent::AsideUpdated { aside } => {
            if let Some(ref mut snap) = state.snapshot
                && snap.thread.id == aside.thread_id
            {
                if let Some(existing) = snap.asides.iter_mut().find(|a| a.id == aside.id) {
                    *existing = aside;
                } else {
                    snap.asides.push(aside);
                }
            }
        }
        DaemonEvent::SymbolicUpdated { snapshot } => {
            state.symbolic = Some(snapshot);
        }
        DaemonEvent::StatusText { text, .. } => {
            state.status_line = text;
        }
        _ => {}
    }
}
