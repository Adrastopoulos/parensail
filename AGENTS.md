# AGENTS.md

## Architecture

Trimarun is a standalone, six-crate Rust workspace:

- `crates/trimarun-protocol`: Pure typed domain models and JSON-RPC wire envelopes split by domain (`src/domain/*`, `src/rpc/*`).
- `crates/trimarun-symbolic`: Embedded Scheme VM, stratified Datalog fact & rule engine, and transactional `stage -> exercise -> commit / rollback` journal.
- `crates/trimarun-plugins`: Capability-gated WebAssembly plugin host with fuel metering, hot-reload, custom MCP tools, lifecycle hooks, status widgets, and pluggable harness drivers.
- `crates/trimarun-daemon` (`trimarund`): Persistent SQLite WAL store, Git worktree/diff-scope/branch-guard/PR engine, built-in Workspace MCP server, gateway auth mux + quota tracker, PTY terminal multiplexer, authenticated mobile companion server, and native drivers for Claude Code, Codex, and Antigravity (ACP).
- `crates/trimarun-desktop` (`trimarun-desktop`): Native 120 FPS GPU workbench with modular views, keyboard-first palette, 4-scope diff inspector, and symbolic/plugin panels.
- `crates/trimarun-cli` (`trimarun`): One-file-per-command CLI and modular terminal workbench.

## Rules

- Keep Trimarun strictly vendor-neutral and standalone.
- Keep every source file focused and modular (avoid monolithic files).
- Never replace native harness tool loops (`claude`, `codex app-server`, `agy acp`) with a custom raw-API agent loop.
- Keep `thread` state (SQLite) decoupled from native harness `session_id` records, and always resume by exact native session ID.
- Preserve the four distinct mid-turn actions: `Queue`, `Steer` (delivery-receipt verified), `Aside` (`btw`, read-only and never cancels the active turn), and `Stop` (`killpg` cleanup without dispatching queued follow-ups).
- Enforce 256-bit capability-token authentication (constant-time comparison) on every mobile companion `/api/*` endpoint.
- Keep workspace file operations strictly confined to the thread's workspace root.
- Verify changes with `cargo fmt --all -- --check`, `cargo clippy --workspace --all-targets -- -D warnings`, and `cargo test --workspace`.
