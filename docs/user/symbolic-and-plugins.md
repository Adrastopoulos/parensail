# Symbolic Scripting, Workspace MCP, and WebAssembly Plugins

Trimarun is live-programmable without restarting the daemon or dropping active threads.

## Scheme Scripting (`init.scm` and `.trimarun/*.scm`)

Trimarun loads `~/.config/trimarun/init.scm` on startup and any `.trimarun/*.scm` scripts in your repository. You can also evaluate expressions live from the **`⌘K`** palette or `trimarun eval`:

```scheme
;; Register a live command in the ⌘K palette and CLI (`trimarun run greet world`)
(define-command "greet" "Say hello"
  (lambda (arg) (string-append "hello " arg)))

;; Register a lifecycle hook (`before-turn`, `after-turn`, `on-handoff`, `before-commit`)
(define-hook "before-turn" "audit-turn"
  (lambda (ctx) (trimarun-log ctx)))

;; Expose a custom MCP tool directly to Claude Code, Codex, and Antigravity
(define-tool "check-license" "Verify SPDX header" "{\"type\":\"object\"}"
  (lambda (args-json) "MIT OK"))

;; Assert Datalog policy facts for Symbolic Policy mode
(assert-fact! "auto-approve" "claude" "Bash" "cargo test*")
(assert-fact! "auto-deny" "*" "Bash" "rm -rf*")
```

### Transactional Live Redefinition (`stage -> exercise -> commit / rollback`)

```bash
trimarun eval '(define-hook "before-turn" "guard" (lambda (ctx) "ok"))' \
  --stage \
  --exercise '(trimarun-assert #t "verified")'
trimarun eval --commit
```

If an exercise assertion fails or a committed hook faults at runtime during a turn, Trimarun automatically rolls back to the last verified generation without crashing or interrupting the thread.

## Datalog Cross-Worktree Overlap Detection

Trimarun continuously tracks modified files per thread as `(thread-file ?thread ?path)` facts and derives `(file-overlap ?thread-a ?thread-b ?path)` automatically. Query facts anytime:

```bash
trimarun facts overlaps
trimarun facts query file-overlap
```

## Built-in Workspace MCP Server

`trimarund` runs a local Streamable-HTTP MCP server (and `trimarun mcp stdio` bridge) exposing Datalog queries, cross-worktree overlap checks, Scheme `(define-tool ...)` tools, and WebAssembly plugin tools to every connected agent.

## Sandboxed WebAssembly Plugins

Install capability-gated `.wasm` plugins into `~/.config/trimarun/plugins/<name>/`:

```toml
# plugin.toml
name = "metrics"
version = "0.1.0"
description = "Custom workspace metrics"
entry = "metrics.wasm"
capabilities = ["mcp_tools", "status_widget"]
status_widget = true

[[mcp_tools]]
name = "repo_metrics"
description = "Summarize repository stats"
```

```bash
trimarun plugin install ./my-plugin
trimarun plugin list
trimarun plugin reload metrics
```

Plugins execute inside a fuel-metered WebAssembly sandbox and cannot access the filesystem or network unless explicitly granted in `plugin.toml`.
