<p align="center">
  <img src=".github/readme/mark.svg" width="76" alt="Trimarun" />
</p>

<h1 align="center">Trimarun</h1>

<p align="center">The native workspace and symbolic control plane for coding agents.</p>

<p align="center">
  <a href="#install">Download</a> ·
  <a href="./docs/user/quickstart.md">CLI</a> ·
  <a href="./docs/user/policies-and-mobile.md">Mobile</a> ·
  <a href="./docs/user/symbolic-and-plugins.md">Symbolic</a> ·
  <a href="#documentation">Docs</a>
</p>

<p align="center">
  <img src=".github/readme/hero.png" width="100%" alt="Trimarun desktop workbench and mobile companion" />
</p>

Run **Claude Code**, **Codex**, and **Antigravity** side-by-side in isolated Git worktrees at 120 FPS, with lossless cross-agent handoff and a 4-scope diff inspector across every turn, commit, and branch. Script live Scheme rules and capability-gated WebAssembly plugins without restarting, and approve, review, or steer running agents straight from your phone.

## Install

```bash
curl -fsSL https://trima.run | sh
```

Or install from source with Cargo:

```bash
cargo install --git https://github.com/gabeql/trimarun trimarun-daemon trimarun-cli trimarun-desktop
```

Download prebuilt macOS & Linux binaries from [trimarun.com](https://trimarun.com) or [GitHub Releases](https://github.com/gabeql/trimarun/releases), launch with `trimarun` (or `trimarun tui`), and pair your phone anytime with `trimarun pair`.

## Documentation

### User Guide

- [Quickstart](./docs/user/quickstart.md) — First repository, worktree threads, mid-turn controls, and cross-agent handoff
- [Diffs & Review](./docs/user/diffs-and-review.md) — Four diff scopes (`Latest Turn`, `Uncommitted`, `By Commit`, `vs Base`), inline review comments, and protected-branch guards
- [Policies & Mobile](./docs/user/policies-and-mobile.md) — Execution modes (`Supervised`, `Accept Edits`, `Symbolic Policy`, `Full Auto`) and QR mobile pairing
- [Symbolic & Plugins](./docs/user/symbolic-and-plugins.md) — Live Scheme scripting (`init.scm`), transactional `stage -> exercise -> commit / rollback`, Workspace MCP server, and WebAssembly plugins

### Internals

- [Architecture](./docs/internals/architecture.md) — Six-crate workspace layout, daemon supervisor, and native GPU views
- [Protocol](./docs/internals/protocol.md) — Typed JSON-RPC transport and native agent harness bridges
- [Contributing](./CONTRIBUTING.md) — Local development setup and verification workflow

## License

[MIT](./LICENSE)
