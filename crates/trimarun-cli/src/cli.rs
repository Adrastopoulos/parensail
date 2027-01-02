use std::path::PathBuf;

use clap::{Parser, Subcommand};

#[derive(Parser)]
#[command(
    name = "trimarun",
    version,
    about = "Native multi-harness workbench and symbolic control plane for Claude Code, Codex, and Antigravity"
)]
pub struct Cli {
    /// Connect to a remote daemon over TCP (e.g. 127.0.0.1:4317)
    #[arg(long, global = true)]
    pub tcp: Option<String>,

    /// Path to config.toml or config.json
    #[arg(long, global = true)]
    pub config: Option<PathBuf>,

    /// Open the Ratatui terminal workbench instead of the GPUI desktop window
    #[arg(long)]
    pub tui: bool,

    #[command(subcommand)]
    pub command: Option<Commands>,
}

#[derive(Subcommand)]
pub enum Commands {
    /// Run the persistent background daemon in the foreground
    Daemon {
        #[arg(long)]
        mobile: bool,
        #[arg(long)]
        mobile_port: Option<u16>,
        #[arg(long)]
        mobile_bind: Option<String>,
    },
    /// Open the native desktop workbench
    Desktop,
    /// Open the native Ratatui terminal workbench
    Tui { path: Option<String> },
    /// Show daemon status, detected harnesses, quotas, symbolic gen, and plugins
    Status,
    /// List threads
    Threads,
    /// Enable the mobile companion server and display a pairing QR code + capability URL
    Pair {
        #[arg(long)]
        rotate: bool,
        #[arg(long)]
        port: Option<u16>,
        #[arg(long)]
        bind: Option<String>,
    },
    /// Create a new thread (optionally in an isolated Git worktree)
    New {
        #[arg(default_value = ".")]
        path: String,
        #[arg(long)]
        harness: Option<String>,
        #[arg(long)]
        model: Option<String>,
        #[arg(long)]
        effort: Option<String>,
        #[arg(long)]
        mode: Option<String>,
        #[arg(long)]
        worktree: bool,
        #[arg(long)]
        branch: Option<String>,
    },
    /// Send a prompt to a thread and stream its response
    Ask {
        thread_id: String,
        prompt: String,
        #[arg(long)]
        steer: bool,
        #[arg(long)]
        queue: bool,
    },
    /// Ask a concurrent read-only side question without interrupting the main turn
    Btw {
        thread_id: String,
        question: String,
        #[arg(long)]
        harness: Option<String>,
    },
    /// Switch a thread's active harness (claude | codex | agy) with structured handoff
    Switch {
        thread_id: String,
        harness: String,
        #[arg(long)]
        model: Option<String>,
    },
    /// Stop an active turn cleanly without dispatching queued follow-ups
    Stop { thread_id: String },
    /// Inspect Git diff for a thread across 4 scopes (latest | uncommitted | commit:<sha> | base)
    Diff {
        thread_id: String,
        path: Option<String>,
        #[arg(long, default_value = "uncommitted")]
        scope: String,
    },
    /// Commit changes in a thread's workspace with protected-branch guard & attribution trailers
    Commit {
        thread_id: String,
        #[arg(short, long)]
        message: String,
        #[arg(long, default_value_t = true)]
        attribution: bool,
        #[arg(long)]
        allow_protected: bool,
    },
    /// Manage per-thread Git worktrees
    Worktree {
        #[command(subcommand)]
        action: WorktreeCmd,
    },
    /// Inspect or create a GitHub PR for a thread's current branch via `gh`
    Pr {
        thread_id: String,
        #[arg(long)]
        create: bool,
        #[arg(long)]
        title: Option<String>,
        #[arg(long)]
        body: Option<String>,
        #[arg(long)]
        draft: bool,
    },
    /// Evaluate Scheme expressions or manage transactional symbolic live patches
    Eval {
        code: Option<String>,
        #[arg(long)]
        stage: bool,
        #[arg(long)]
        exercise: Option<String>,
        #[arg(long)]
        commit: bool,
        #[arg(long)]
        rollback: bool,
    },
    /// Run a live Scheme or plugin-registered command by name
    Run {
        name: String,
        #[arg(default_value = "")]
        arg: String,
    },
    /// Query or mutate the live Datalog fact store and inspect cross-worktree file overlaps
    Facts {
        #[command(subcommand)]
        action: FactsCmd,
    },
    /// Manage capability-gated WebAssembly plugins
    Plugin {
        #[command(subcommand)]
        action: PluginCmd,
    },
    /// Interact with or serve Trimarun's built-in Workspace MCP server
    Mcp {
        #[command(subcommand)]
        action: McpCmd,
    },
}

#[derive(Subcommand)]
pub enum WorktreeCmd {
    List {
        thread_id: String,
    },
    New {
        thread_id: String,
        branch: String,
    },
    Remove {
        thread_id: String,
        path: String,
        #[arg(long)]
        force: bool,
    },
}

#[derive(Subcommand)]
pub enum FactsCmd {
    List,
    Query {
        relation: String,
        pattern: Vec<String>,
    },
    Assert {
        relation: String,
        args: Vec<String>,
    },
    Retract {
        relation: String,
        args: Vec<String>,
    },
    Overlaps,
}

#[derive(Subcommand)]
pub enum PluginCmd {
    List,
    Install { path: String },
    Reload { name: Option<String> },
    Inspect { name: String },
    Enable { name: String },
    Disable { name: String },
}

#[derive(Subcommand)]
pub enum McpCmd {
    Tools,
    Call {
        name: String,
        #[arg(default_value = "{}")]
        arguments: String,
    },
    Stdio,
}
