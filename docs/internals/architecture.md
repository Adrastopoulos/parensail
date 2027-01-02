# Architecture

Trimarun separates UI rendering, durable thread orchestration, symbolic reasoning, and plugin isolation into six crates:

```text
crates/
├── trimarun-protocol   # Pure serde domain models + RPC/event contracts
├── trimarun-symbolic   # Embedded Scheme VM, Datalog engine, transactional journal
├── trimarun-plugins    # Fuel-metered WebAssembly sandbox & manifest loader
├── trimarun-daemon     # Persistent trimarund supervisor (SQLite WAL, VCS, MCP, Gateway, Mobile, Harnesses)
├── trimarun-desktop    # Native GPU desktop workbench (theme, keymap, state, views)
└── trimarun-cli        # One-file-per-command CLI + terminal UI
```

## Daemon Supervisor (`trimarund`)

- **Storage (`src/storage/`)**: SQLite in WAL mode storing projects, threads, native harness session pointers, messages, tool calls, approvals, pending mid-turn inputs, asides, handoffs, latest-turn diff snapshots, persisted Datalog facts, and plugin states.
- **Orchestrator (`src/orchestrator/`)**: Decouples durable threads from native agent session IDs, coordinates `Queue` / `Steer` / `Aside` / `Stop`, evaluates per-thread execution policies, and invokes lifecycle hooks safely.
- **VCS Engine (`src/vcs/`)**: Manages isolated Git worktrees, 4 diff scopes, staging/reverting, AI attribution trailers, GitHub PR queries, and protected-branch guards.
- **Gateway Mux & Quota Tracker (`src/gateway/`)**: Ephemeral loopback HTTP proxy injecting dynamic OIDC/command auth headers, retrying HTTP 401 atomically, and classifying upstream `x-ratelimit-*` / `429` signals into `Healthy`, `Throttled`, or `Exhausted`.
- **Workspace MCP Server (`src/mcp/`)**: Exposes Datalog queries, overlap alerts, Scheme tools, and Wasm plugin tools over JSON-RPC 2.0 (HTTP and stdio).
- **Mobile Companion (`src/mobile/`)**: Authenticated HTTP + SSE server serving a zero-dependency mobile web client.

## Native Desktop (`trimarun-desktop`)

- **Theme & Keymap (`src/theme/`, `src/keymap/`)**: Semantic design tokens and global keyboard actions (`⌘K`, `⌘P`, `⌘\`, `⌘⇧D`, `⌘J`, `⌘⇧S`, `⌘B`).
- **State Bridge (`src/state/`)**: Asynchronous Tokio bridge streaming daemon events into reactive UI state without blocking frame rendering.
- **Views (`src/views/`)**: Crisp single-responsibility components for the titlebar, sidebar, split thread panes, turn timeline, tool/approval cards, composer, 4-scope diff panel, code editor, terminal drawer, command/eval palette, symbolic inspector, plugin manager, and QR pairing modal.
