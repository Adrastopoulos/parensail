# Permissions

What runs without asking, and how you allow more.

Code of the agent runs in a sandbox. It can write in the workspace and has no network. What leaves the sandbox asks you.

| Option | Code in the sandbox | Commands and tools outside |
|---|---|---|
| `--read-only` | runs, but cannot write | off |
| `--ask` | asks for each cell | asks |
| none | runs | asks, unless you allowed it |
| `--auto` | runs | blocked, unless you allowed it |
| `--full` | runs | runs with the rights of your account |

`--full` is not a sandbox. Sign-ins and sensitive pushes still ask.

Commits, branches, and pushes of new commits to a task branch need no approval.

`(permissions)` in a chat shows and changes the mode and your approvals. `(permissions :keep)` saves the approvals for this project.

## Allow more from the start

- `--allow-command '["make" "install"]'` allows one exact command.
- `--read PATH` lets the sandbox read one more file or directory. `(allow-read "path")` does the same in a chat.
- `--tool FILE` adds a program that you trust to the sandbox.

`:executables` and `:home-paths` in the settings do the last two for every chat.

## Your own rules

`:policy-file` in the settings names a file with Clojure. Its last value is a function that gets `{:command line :argv args :cwd dir}`, `{:write dir}` or `{:read path}`. It returns the reason to refuse, or nil. [`examples/policy.clj`](https://github.com/gabeql/parensail/blob/main/examples/policy.clj) is one.
