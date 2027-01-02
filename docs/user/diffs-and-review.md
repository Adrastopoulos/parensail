# Diffs, Review Comments, and Branch Guards

## Four Diff Scopes

Press **`⌘⇧D`** in Trimarun Desktop (or pass `--scope` to `trimarun diff`) to inspect changes across four scopes:

| Scope | CLI Flag | What It Shows |
| --- | --- | --- |
| **Latest Turn** | `--scope latest` | Exact files and hunks modified during the most recent agent turn. |
| **Uncommitted** | `--scope uncommitted` | Current working tree and staged index changes (default). |
| **By Commit** | `--scope commit:<sha>` | Patch for any individual commit on the thread's branch. |
| **vs Base** | `--scope base` | Full feature-branch diff against `origin/main` / `main`. |

Toggle between **Unified** and **Split** diff layouts directly from the diff panel header.

## Inline Diff Review Batches

Click any added, removed, or context line in the Diff panel (desktop or mobile) to attach an inline review comment. Queue as many comments across files as you like, then click **Send to Agent** to dispatch a single structured prompt referencing every file, line number, and hunk header.

## Protected Branch Guard

Trimarun guards `main`, `master`, `production`, and `release` against accidental direct commits or pushes:

- In the desktop Diff panel, a warning banner offers a **1-click worktree spin-up** onto a fresh feature branch.
- From the CLI, `trimarun commit` refuses direct commits on protected branches unless `--allow-protected` is explicitly passed.

## Commits & Pull Requests

Commits optionally include standard AI attribution trailers (`AI-Agent`, `AI-Model`, `AI-Effort`, `AI-Session-Id`). Inspect or open pull requests directly with `trimarun pr <thread-id>` or `trimarun pr <thread-id> --create`.
