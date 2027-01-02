# Execution Policies and Mobile Companion

## Granular Execution Policies

Every thread can switch its execution policy at any time:

- **Supervised (`ask`)**: Prompts before file writes, shell commands, and network operations.
- **Accept Edits (`workspace`)**: Auto-approves workspace file edits while prompting on shell and network commands.
- **Symbolic Policy (`symbolic`)**: Evaluates every tool request against live Datalog `(auto-approve ...)` and `(auto-deny ...)` facts in your symbolic engine (deny always wins).
- **Full Auto (`auto`)**: Auto-approves workspace tools and commands for trusted isolated worktrees.
- **Read Only (`read-only`)**: Blocks all mutating actions and file writes.

## Mobile Companion & QR Pairing

Approve tool requests, inspect diffs, add inline review comments, or steer agents from your phone over LAN or Tailscale:

```bash
trimarun pair
```

Or click **Pair Mobile** in Trimarun Desktop.

### Security Model

- Generates a 256-bit cryptographically random capability token stored locally with `0600` permissions.
- Every `/api/rpc` and `/api/events` request is verified using constant-time byte comparison.
- The pairing URL passes the token in the URL fragment (`/#token=...`), which the mobile web app immediately strips from the address bar.
- Rotate tokens anytime with `trimarun pair --rotate` or the **Rotate Token** button in the desktop modal.
