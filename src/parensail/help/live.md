# Live changes

Let Parensail change its own commands, terminal and agent loop.

Ask for a change, and the agent makes it while the chat goes on. It is tried in a separate process first. If a turn fails with it, the last version that completed a turn returns.

- `(live)` shows the changes.
- `(live :undo)` takes back the last one.
- `(live :reset)` returns to the release.
- `(live :save)` keeps them for later chats. The release opens first then, and your changes take over a moment later.
- `(self/source "name")` shows any code of Parensail.

After a change, what widens access needs a key of yours, for changed code could press a button for you.

`--clean` starts without saved changes. Ctrl+\ restarts the live code, also when nothing else responds.

`(reload)` loads the release that is installed now, and the chat goes on.
