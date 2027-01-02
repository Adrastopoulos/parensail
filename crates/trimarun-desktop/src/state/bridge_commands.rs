use trimarun_protocol::{
    BranchGuardStatus, CommitResult, CommitSummary, DaemonEvent, DaemonStatus, DiffResult,
    DiffReviewComment, DiffScope, FileContent, GitStatusSnapshot, HarnessId, MidTurnAction,
    MobilePairingInfo, PermissionMode, PluginInfo, PrInfo, Project, QuotaHealth,
    SymbolicEvalResult, SymbolicSnapshot, TerminalInfo, Thread, ThreadSnapshot, WorktreeInfo,
};

#[derive(Debug)]
pub enum UiCommand {
    SelectThread(String),
    SelectSecondaryThread(String),
    CreateThread {
        root_path: String,
        harness: HarnessId,
        create_worktree: bool,
        branch_name: Option<String>,
    },
    SwitchHarness {
        thread_id: String,
        harness: HarnessId,
    },
    SetMode {
        thread_id: String,
        mode: PermissionMode,
    },
    SendMessage {
        thread_id: String,
        text: String,
        action: MidTurnAction,
    },
    CancelPending {
        thread_id: String,
        pending_id: String,
    },
    StopTurn(String),
    AskAside {
        thread_id: String,
        question: String,
    },
    ResolveApproval {
        thread_id: String,
        approval_id: String,
        allow: bool,
    },
    RefreshWorkspace {
        thread_id: String,
        scope: DiffScope,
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
    StageAll(String),
    UnstageAll(String),
    Commit {
        thread_id: String,
        message: String,
        attribution: bool,
        allow_protected: bool,
    },
    CreatePr {
        thread_id: String,
        title: Option<String>,
        draft: bool,
    },
    DispatchReviewComments {
        thread_id: String,
        comments: Vec<DiffReviewComment>,
        note: Option<String>,
        action: MidTurnAction,
    },
    RequestMobilePairing {
        enable: bool,
        rotate: bool,
    },
    CreateWorktree {
        thread_id: String,
        branch_name: String,
    },
    TerminalEnsure(String),
    TerminalWrite {
        terminal_id: String,
        data: String,
    },
    SymbolicRefresh,
    SymbolicEval {
        code: String,
        stage_only: bool,
        exercise: Option<String>,
    },
    SymbolicCommit,
    SymbolicRollback,
    SymbolicRunCommand {
        name: String,
        arg: String,
    },
    PluginRefresh,
    PluginReload(Option<String>),
    PluginSetEnabled {
        name: String,
        enabled: bool,
    },
}

#[derive(Debug)]
pub struct WorkspacePayload {
    pub thread_id: String,
    pub files: Vec<String>,
    pub git_status: GitStatusSnapshot,
    pub diff: DiffResult,
    pub commits: Vec<CommitSummary>,
    pub branch_guard: BranchGuardStatus,
    pub worktrees: Vec<WorktreeInfo>,
    pub pr: Option<PrInfo>,
}

#[derive(Debug)]
pub enum BridgeUpdate {
    Connected(Box<DaemonStatus>),
    Error(String),
    Lists {
        projects: Vec<Project>,
        threads: Vec<Thread>,
    },
    Snapshot(Box<ThreadSnapshot>),
    SecondarySnapshot(Box<ThreadSnapshot>),
    Workspace(Box<WorkspacePayload>),
    PrLoaded {
        thread_id: String,
        pr: Option<PrInfo>,
    },
    MobilePairing(Box<MobilePairingInfo>),
    FileLoaded(FileContent),
    FileSaved(String),
    Committed(CommitResult),
    TerminalReady {
        info: TerminalInfo,
        scrollback: String,
    },
    SymbolicLoaded(Box<SymbolicSnapshot>),
    SymbolicEvalDone(SymbolicEvalResult),
    CommandOutput(String),
    PluginsLoaded(Vec<PluginInfo>),
    QuotasLoaded(Vec<QuotaHealth>),
    Event(Box<DaemonEvent>),
}
