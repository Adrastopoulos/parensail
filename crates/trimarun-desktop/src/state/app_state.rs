use trimarun_protocol::{
    BranchGuardStatus, CommitSummary, DaemonEvent, DaemonStatus, DiffCommentSide, DiffResult,
    DiffReviewComment, DiffScope, GitStatusSnapshot, MobilePairingInfo, PluginInfo, PrInfo,
    Project, QuotaHealth, SymbolicSnapshot, TerminalInfo, Thread, ThreadSnapshot, ThreadStatus,
    WorktreeInfo,
};

use crate::syntax::{ParsedDiffFile, parse_unified_diff};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum LeftTab {
    Threads,
    Files,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum RightTab {
    Diff,
    Editor,
    Asides,
    Symbolic,
    Plugins,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum DiffViewMode {
    Unified,
    Split,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum PaletteMode {
    Closed,
    CommandAndEval,
    FilePicker,
}

#[derive(Clone)]
pub struct ReviewDraftTarget {
    pub file_idx: usize,
    pub line_idx: usize,
    pub path: String,
    pub line_number: u32,
    pub side: DiffCommentSide,
    pub hunk_header: String,
    pub line_text: String,
}

pub struct AppState {
    pub daemon_status: Option<DaemonStatus>,
    pub projects: Vec<Project>,
    pub threads: Vec<Thread>,
    pub snapshot: Option<ThreadSnapshot>,
    pub secondary_snapshot: Option<ThreadSnapshot>,
    pub split_threads: bool,

    pub files: Vec<String>,
    pub git_status: Option<GitStatusSnapshot>,
    pub diff_scope: DiffScope,
    pub diff_result: Option<DiffResult>,
    pub parsed_diff: Vec<ParsedDiffFile>,
    pub commits: Vec<CommitSummary>,
    pub branch_guard: Option<BranchGuardStatus>,
    pub worktrees: Vec<WorktreeInfo>,
    pub pr_info: Option<PrInfo>,

    pub open_file_path: Option<String>,
    pub open_file_content: String,
    pub editor_edit_mode: bool,

    pub terminal_open: bool,
    pub terminal_info: Option<TerminalInfo>,
    pub terminal_output: String,

    pub symbolic: Option<SymbolicSnapshot>,
    pub symbolic_eval_preview: Option<String>,
    pub plugins: Vec<PluginInfo>,
    pub quotas: Vec<QuotaHealth>,

    pub left_tab: LeftTab,
    pub right_tab: RightTab,
    pub diff_mode: DiffViewMode,
    pub palette_mode: PaletteMode,
    pub attribution_enabled: bool,
    pub show_new_thread_bar: bool,
    pub show_pair_modal: bool,
    pub mobile_pairing: Option<MobilePairingInfo>,

    pub review_target: Option<ReviewDraftTarget>,
    pub review_comments: Vec<DiffReviewComment>,

    pub status_banner: Option<String>,
    pub error_banner: Option<String>,
}

impl Default for AppState {
    fn default() -> Self {
        Self {
            daemon_status: None,
            projects: Vec::new(),
            threads: Vec::new(),
            snapshot: None,
            secondary_snapshot: None,
            split_threads: false,
            files: Vec::new(),
            git_status: None,
            diff_scope: DiffScope::Uncommitted,
            diff_result: None,
            parsed_diff: Vec::new(),
            commits: Vec::new(),
            branch_guard: None,
            worktrees: Vec::new(),
            pr_info: None,
            open_file_path: None,
            open_file_content: String::new(),
            editor_edit_mode: false,
            terminal_open: false,
            terminal_info: None,
            terminal_output: String::new(),
            symbolic: None,
            symbolic_eval_preview: None,
            plugins: Vec::new(),
            quotas: Vec::new(),
            left_tab: LeftTab::Threads,
            right_tab: RightTab::Diff,
            diff_mode: DiffViewMode::Unified,
            palette_mode: PaletteMode::Closed,
            attribution_enabled: true,
            show_new_thread_bar: false,
            show_pair_modal: false,
            mobile_pairing: None,
            review_target: None,
            review_comments: Vec::new(),
            status_banner: Some("Connecting to trimarund...".to_string()),
            error_banner: None,
        }
    }
}

impl AppState {
    pub fn selected_thread_id(&self) -> Option<String> {
        self.snapshot.as_ref().map(|s| s.thread.id.clone())
    }

    pub fn set_diff(&mut self, diff: DiffResult) {
        let mut combined = diff.staged_patch.clone();
        if !diff.patch.is_empty() {
            if !combined.is_empty() && !combined.ends_with('\n') {
                combined.push('\n');
            }
            combined.push_str(&diff.patch);
        }
        self.parsed_diff = parse_unified_diff(&combined);
        self.diff_scope = diff.scope.clone();
        self.diff_result = Some(diff);
    }

    pub fn next_diff_scope(&self) -> DiffScope {
        match self.diff_scope {
            DiffScope::LatestTurn => DiffScope::Uncommitted,
            DiffScope::Uncommitted => {
                if let Some(first) = self.commits.first() {
                    DiffScope::Commit(first.sha.clone())
                } else {
                    DiffScope::AgainstBase
                }
            }
            DiffScope::Commit(_) => DiffScope::AgainstBase,
            DiffScope::AgainstBase => DiffScope::LatestTurn,
        }
    }

    /// Applies a live daemon event. Returns `Some(thread_id)` if a turn just completed and workspace should refresh.
    pub fn apply_event(&mut self, ev: DaemonEvent) -> Option<String> {
        match ev {
            DaemonEvent::ThreadUpdated { thread } => {
                if let Some(t) = self.threads.iter_mut().find(|x| x.id == thread.id) {
                    *t = thread.clone();
                } else {
                    self.threads.insert(0, thread.clone());
                }
                let mut finished_id = None;
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == thread.id
                {
                    if snap.thread.status == ThreadStatus::Running
                        && thread.status == ThreadStatus::Idle
                    {
                        finished_id = Some(thread.id.clone());
                    }
                    snap.thread = thread.clone();
                }
                if let Some(ref mut snap2) = self.secondary_snapshot
                    && snap2.thread.id == thread.id
                {
                    snap2.thread = thread;
                }
                return finished_id;
            }
            DaemonEvent::ThreadDeleted { thread_id } => {
                self.threads.retain(|t| t.id != thread_id);
                if self
                    .snapshot
                    .as_ref()
                    .is_some_and(|s| s.thread.id == thread_id)
                {
                    self.snapshot = None;
                }
            }
            DaemonEvent::MessageCreated { message } => {
                for snap in [&mut self.snapshot, &mut self.secondary_snapshot]
                    .into_iter()
                    .flatten()
                {
                    if snap.thread.id == message.thread_id
                        && !snap.messages.iter().any(|m| m.id == message.id)
                    {
                        snap.messages.push(message.clone());
                    }
                }
            }
            DaemonEvent::MessageDelta {
                thread_id,
                message_id,
                delta,
            } => {
                for snap in [&mut self.snapshot, &mut self.secondary_snapshot]
                    .into_iter()
                    .flatten()
                {
                    if snap.thread.id == thread_id
                        && let Some(m) = snap.messages.iter_mut().find(|x| x.id == message_id)
                    {
                        m.content.push_str(&delta);
                    }
                }
            }
            DaemonEvent::MessageUpdated { message } => {
                for snap in [&mut self.snapshot, &mut self.secondary_snapshot]
                    .into_iter()
                    .flatten()
                {
                    if snap.thread.id == message.thread_id
                        && let Some(m) = snap.messages.iter_mut().find(|x| x.id == message.id)
                    {
                        *m = message.clone();
                    }
                }
            }
            DaemonEvent::ToolUpdated { tool_call } => {
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == tool_call.thread_id
                {
                    if let Some(t) = snap.tool_calls.iter_mut().find(|x| x.id == tool_call.id) {
                        *t = tool_call;
                    } else {
                        snap.tool_calls.push(tool_call);
                    }
                }
            }
            DaemonEvent::ApprovalCreated { approval } => {
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == approval.thread_id
                {
                    snap.approvals.push(approval);
                }
            }
            DaemonEvent::ApprovalResolved { approval } => {
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == approval.thread_id
                    && let Some(a) = snap.approvals.iter_mut().find(|x| x.id == approval.id)
                {
                    *a = approval;
                }
            }
            DaemonEvent::PendingUpdated {
                thread_id,
                pending_inputs,
            } => {
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == thread_id
                {
                    snap.pending_inputs = pending_inputs;
                }
            }
            DaemonEvent::AsideUpdated { aside } => {
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == aside.thread_id
                {
                    if let Some(a) = snap.asides.iter_mut().find(|x| x.id == aside.id) {
                        *a = aside;
                    } else {
                        snap.asides.push(aside);
                    }
                }
            }
            DaemonEvent::HandoffCreated { handoff } => {
                if let Some(ref mut snap) = self.snapshot
                    && snap.thread.id == handoff.thread_id
                {
                    snap.latest_handoff = Some(handoff);
                }
            }
            DaemonEvent::StatusText { text, .. } => {
                self.status_banner = Some(text);
            }
            DaemonEvent::TerminalData { terminal_id, data } => {
                if self
                    .terminal_info
                    .as_ref()
                    .is_some_and(|t| t.id == terminal_id)
                {
                    self.terminal_output.push_str(&data);
                    if self.terminal_output.len() > 64 * 1024 {
                        let drop_n = self.terminal_output.len() - 64 * 1024;
                        let mut idx = drop_n;
                        while !self.terminal_output.is_char_boundary(idx)
                            && idx < self.terminal_output.len()
                        {
                            idx += 1;
                        }
                        self.terminal_output.drain(..idx);
                    }
                }
            }
            DaemonEvent::TerminalExit { terminal_id, .. } => {
                if let Some(ref mut t) = self.terminal_info
                    && t.id == terminal_id
                {
                    t.alive = false;
                }
            }
            DaemonEvent::QuotaUpdated { quota } => {
                if let Some(q) = self
                    .quotas
                    .iter_mut()
                    .find(|x| x.provider == quota.provider)
                {
                    *q = quota;
                } else {
                    self.quotas.push(quota);
                }
            }
            DaemonEvent::SymbolicUpdated { snapshot } => {
                self.symbolic = Some(snapshot);
            }
            DaemonEvent::FileOverlapDetected { overlaps } => {
                if let Some(ref mut sym) = self.symbolic {
                    sym.overlaps = overlaps;
                }
            }
            DaemonEvent::PluginUpdated { plugins } => {
                self.plugins = plugins;
            }
        }
        None
    }
}
