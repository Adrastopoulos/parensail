# Wire Protocol and Harness Bridges

## Client-Daemon Transport

Clients (`trimarun-desktop`, `trimarun`, and the Mobile Companion) communicate with `trimarund` using newline-delimited JSON-RPC frames over a `0600` Unix domain socket (or optional TCP listener).

- **Requests**: `RpcRequestEnvelope { id, op, ... }` defined in `crates/trimarun-protocol/src/rpc/request.rs`.
- **Responses**: `ServerMessage::Response { id, ok, result, error }`.
- **Live Events**: `ServerMessage::Event { event: DaemonEvent }` streamed after `Subscribe { thread_id }`.

## Native Harness Drivers

Trimarun drives each coding agent through its native structured protocol rather than scraping terminal output or replacing its tool loop:

1. **Claude Code (`src/harnesses/claude.rs`)**: Bidirectional `--input-format stream-json` / `--output-format stream-json` control channel supporting `--resume <session_id>`, live `priority: "next"` steer delivery receipts, and interactive `can_use_tool` permission routing.
2. **Codex (`src/harnesses/codex.rs`)**: `codex app-server --listen stdio://` JSON-RPC session with `thread/start`, `thread/resume`, `thread/fork`, `turn/steer` (echoed `clientUserMessageId`), and approval RPC handling.
3. **Antigravity (`src/harnesses/acp.rs`)**: Agent Client Protocol v1 over stdio (`initialize`, `session/new`, `session/resume`, `session/fork`, `session/prompt`, `session/request_permission`, and workspace-confined `fs/*` handlers).
4. **Custom Plugin Harnesses (`src/harnesses/custom.rs`)**: Delegates turns to WebAssembly plugins exporting `run_harness_turn` with the `harness_driver` capability.

Every harness subprocess runs in its own Unix process group (`setsid`) so `Stop` reliably terminates the entire descendant tree via `killpg`.
