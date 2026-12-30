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

`--full` is not a sandbox. Sign-ins and sensitive pushes still ask. `:full true` in the settings keeps it on.

`(permissions)` in a chat shows the mode and your approvals, and changes them. `(permissions :keep)` saves the approvals for this project.

## Allow one thing

- You can approve a request once or for the session. An approval can also cover a tool, a server, or a command such as `make install`.
- `--allow-command '["make" "install"]'` allows one exact command from the start. You can repeat it.
- `--read PATH` lets the sandbox read one more file or directory. `(allow-read "path")` does the same in a chat.
- `--tool FILE` adds a program that you trust to the sandbox.

Commits, branches, and pushes of new commits to a task branch need no approval.

## What the sandbox sees

- `:executables ["~/bin/tool"]` in the settings adds programs for every chat. Only the named files can be read, not the files beside them. Programs of the system come first.
- `:home-paths ["~/.cache/tool"]` names parts of your home that commands and Git hooks can read. They find them at the same place in their own home.
- On macOS, `swift`, `swiftc` and `clang` work. Swift code with macros needs `-disable-sandbox`, because one sandbox cannot run in another. Swift packages can need `host/run`.

## Your own rules

`:policy-file` names a file with Clojure that you trust, beside the settings. Its last value is a function of one of these maps:

```clojure
{:command line :argv args :cwd dir}
{:write dir}
{:read path}
```

It returns the reason to refuse, or nil. It judges commands and directories, not every line of code. To judge a line by the programs that it runs, and not by its words, see [`examples/policy.clj`](https://github.com/gabeql/parensail/blob/main/examples/policy.clj).
