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

`--full` is not a sandbox. It asks only to sign in.

Commits and branches need no approval. A push is a command outside the sandbox like any other. An explicit `(shell "command")` line runs with your account, subject to your own policy.

A question has a menu: `y` allows it once, `a` for this session, `p` always for this project, and `n` or Esc refuses. The arrows and Enter work too. What `p` saves stands in the menu.

## Rules

A rule names an operation and, optionally, the arguments it matches:

```clojure
{:permissions {:allow ["Bash(npm test *)" "WebFetch(domain:example.org)" "WebSearch"]
               :ask ["Bash(git push *)"]
               :deny ["Bash(rm *)" "mcp__mail"]}}
```

`Bash` is a command outside the sandbox, and `Edit(//directory/**)` another directory to write in. A rule that denies comes first, then one that asks, then one that allows. The first two count with `--full` too.

This entry of the settings counts everywhere. `(permissions :allow "Bash(npm test *)")` saves a rule for the project, as do `:ask` and `:deny`. `(permissions :forget "Bash(npm test *)")` removes it, and `(permissions)` lists all.

## Allow more from the start

- `--allow RULE` and `--deny RULE` add a rule for one start.
- `--read PATH` lets the sandbox read one more file or directory. `(allow-read "path")` does the same in a chat.
- `--tool FILE` adds a program that you trust to the sandbox.

`:executables` and `:home-paths` in the settings do the last two for every chat.

## Your own code

`:policy-file` in the settings names a file with Clojure. Its last value is a function that gets `{:command line :argv args :cwd dir}`, `{:write dir}` or `{:read path}`. It returns the reason to refuse, or nil. [`examples/policy.clj`](https://github.com/gabeql/parensail/blob/main/examples/policy.clj) is one.
