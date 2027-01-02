# Quickstart

Trimarun runs **Claude Code**, **Codex**, and **Antigravity** side-by-side against your local Git repositories, with isolated worktrees, unified diffs, and lossless cross-agent handoff.

## 1. Launch Trimarun

```bash
trimarun          # Opens the native GPU desktop workbench
trimarun tui      # Opens the terminal workbench
trimarun status   # Checks detected agent CLIs, MCP URL, and quota health
```

`trimarun` automatically starts the persistent background daemon (`trimarund`) over a local Unix socket (`0600`).

## 2. Create a Worktree Thread

Spin up an isolated Git worktree branch so multiple agents can work in parallel without colliding on your working tree:

```bash
trimarun new . --harness claude --worktree --branch feat/auth-refresh
```

Or click **+ New** in the desktop sidebar and enter a branch name.

## 3. Mid-Turn Controls & Cross-Agent Handoff

While a turn is streaming:

- **Queue (`⌥↵`)**: Persists a follow-up prompt that runs automatically once the current turn finishes.
- **Steer (`⌘⇧↵`)**: Injects live guidance mid-turn with verified delivery receipts.
- **Aside (`⌘B` or `btw ...`)**: Runs a concurrent, read-only side question without cancelling or polluting the active turn.
- **Stop (`Esc`)**: Terminates the active agent process tree cleanly without dispatching queued follow-ups.

Switch harnesses at any time (`trimarun switch <thread-id> codex` or click a harness pill in the titlebar). Trimarun builds a structured handoff packet with the original objective, recent tool activity, and Git state — and resumes each harness's native session ID when you switch back.
