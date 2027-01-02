use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::domain::{
    DiffReviewComment, DiffScope, EffortLevel, HarnessId, MidTurnAction, PermissionMode,
};

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RpcRequestEnvelope {
    pub id: String,
    #[serde(flatten)]
    pub request: ClientRequest,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "op", rename_all = "snake_case")]
pub enum ClientRequest {
    Ping,
    Status,
    ListProjects,
    ListThreads,
    GetThread {
        thread_id: String,
    },
    CreateThread {
        root_path: String,
        title: Option<String>,
        harness: Option<HarnessId>,
        model: Option<String>,
        effort: Option<EffortLevel>,
        mode: Option<PermissionMode>,
        #[serde(default)]
        create_worktree: bool,
        branch_name: Option<String>,
    },
    DeleteThread {
        thread_id: String,
    },
    UpdateThread {
        thread_id: String,
        title: Option<String>,
        model: Option<String>,
        effort: Option<Option<EffortLevel>>,
        mode: Option<PermissionMode>,
    },
    SwitchHarness {
        thread_id: String,
        harness: HarnessId,
        model: Option<String>,
        effort: Option<EffortLevel>,
    },
    SendMessage {
        thread_id: String,
        text: String,
        #[serde(default = "default_send_action")]
        action: MidTurnAction,
    },
    CancelPending {
        thread_id: String,
        pending_id: String,
    },
    StopTurn {
        thread_id: String,
    },
    AskAside {
        thread_id: String,
        question: String,
        harness: Option<HarnessId>,
        model: Option<String>,
    },
    ResolveApproval {
        thread_id: String,
        approval_id: String,
        allow: bool,
    },
    HandoffPreview {
        thread_id: String,
        target_harness: HarnessId,
    },
    ListFiles {
        thread_id: String,
    },
    ReadFile {
        thread_id: String,
        path: String,
    },
    WriteFile {
        thread_id: String,
        path: String,
        content: String,
    },
    GitStatus {
        thread_id: String,
    },
    GitDiff {
        thread_id: String,
        path: Option<String>,
        #[serde(default)]
        scope: Option<DiffScope>,
    },
    GitLog {
        thread_id: String,
        #[serde(default = "default_log_limit")]
        limit: usize,
    },
    BranchGuardCheck {
        thread_id: String,
    },
    GitStage {
        thread_id: String,
        paths: Option<Vec<String>>,
        patch: Option<String>,
    },
    GitUnstage {
        thread_id: String,
        paths: Option<Vec<String>>,
        patch: Option<String>,
    },
    GitRevert {
        thread_id: String,
        path: String,
        #[serde(default)]
        staged: bool,
    },
    GitCommit {
        thread_id: String,
        message: String,
        paths: Option<Vec<String>>,
        #[serde(default = "default_true")]
        attribution: bool,
        #[serde(default)]
        allow_protected: bool,
    },
    GitPrStatus {
        thread_id: String,
    },
    GitCreatePr {
        thread_id: String,
        title: Option<String>,
        body: Option<String>,
        #[serde(default)]
        draft: bool,
    },
    DispatchReviewComments {
        thread_id: String,
        comments: Vec<DiffReviewComment>,
        note: Option<String>,
        #[serde(default = "default_send_action")]
        action: MidTurnAction,
    },
    MobilePairing {
        #[serde(default)]
        enable: bool,
        #[serde(default)]
        rotate: bool,
        port: Option<u16>,
        bind_addr: Option<String>,
    },
    ListWorktrees {
        thread_id: String,
    },
    CreateWorktree {
        thread_id: String,
        branch_name: String,
        base_ref: Option<String>,
    },
    RemoveWorktree {
        thread_id: String,
        worktree_path: String,
        #[serde(default)]
        force: bool,
    },
    TerminalCreate {
        thread_id: Option<String>,
        cwd: Option<String>,
        cols: Option<u16>,
        rows: Option<u16>,
    },
    TerminalList {
        thread_id: Option<String>,
    },
    TerminalWrite {
        terminal_id: String,
        data: String,
    },
    TerminalResize {
        terminal_id: String,
        cols: u16,
        rows: u16,
    },
    TerminalKill {
        terminal_id: String,
    },
    TerminalScrollback {
        terminal_id: String,
    },
    SymbolicSnapshot,
    SymbolicEval {
        code: String,
        #[serde(default)]
        stage_only: bool,
        #[serde(default)]
        exercise: Option<String>,
    },
    SymbolicCommit,
    SymbolicRollback,
    SymbolicRunCommand {
        name: String,
        #[serde(default)]
        arg: String,
    },
    FactsQuery {
        relation: Option<String>,
        #[serde(default)]
        pattern: Vec<String>,
    },
    FactsAssert {
        relation: String,
        args: Vec<String>,
    },
    FactsRetract {
        relation: String,
        args: Vec<String>,
    },
    FactsOverlaps,
    PluginList,
    PluginInstall {
        source_dir: String,
    },
    PluginReload {
        name: Option<String>,
    },
    PluginInspect {
        name: String,
    },
    PluginSetEnabled {
        name: String,
        enabled: bool,
    },
    QuotaStatus,
    McpToolsList,
    McpToolCall {
        name: String,
        #[serde(default)]
        arguments: Value,
    },
    Subscribe {
        thread_id: Option<String>,
    },
}

fn default_send_action() -> MidTurnAction {
    MidTurnAction::Send
}

fn default_true() -> bool {
    true
}

fn default_log_limit() -> usize {
    25
}
