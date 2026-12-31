# Extend

Instructions, your own code, and changes to Parensail itself.

## Instructions

Parensail reads [AGENTS.md](https://agents.md) files and [Agent Skills](https://agentskills.io) in `.agents/skills`. Your own for all projects are `~/.config/parensail/AGENTS.md` and `~/.agents/skills`.

Rules are Markdown files in `.agents/rules`, of a project or of your home. The front matter `alwaysApply: true` adds one to every chat, and `description` tells the agent when to read it. In your home, `condition` is a regular expression: the first cell that matches waits until the agent has read the rule.

## Plugins

`:plugins` in the settings names folders with [Agent Plugins](https://agent-plugins.org), an open format for skills and MCP servers. `(help "settings")` says more.

## Hooks

`:hooks-file` in the settings names a file with Clojure, which runs with the rights of your account. Its last value is a map of functions, all optional:

- `:activity` adds rows to the desktop when you open or refresh a chat. It receives only `{:session id}` and returns a vector of `{:id "…" :label "…" :state "…"}`. The agent does not get these rows.
- `:before-call` can refuse a call of the model.
- `:on-cell` observes an approved cell that can write, before it starts and when it ends.
- `:on-message` gets each prompt and answer.
- `:on-waiting` is called when the chat has waited a minute for you.
- `:beside` runs beside the chat.
- `:functions` are new functions for the model and you.
- `:memory` connects a store of facts, for example of a team.

[`examples/hooks.clj`](https://github.com/gabeql/parensail/blob/main/examples/hooks.clj) says what each one gets and returns, and [`examples/shared-memory.clj`](https://github.com/gabeql/parensail/blob/main/examples/shared-memory.clj) does so for a store. `(reload)` reads the file again.

To use several maps of hooks, end the file with `(parensail.hooks/compose map-1 map-2)`. Every function for the same event stays active. Do not use `merge`, which keeps only the last one.

## Live changes

Ask for a change to the commands, the terminal or the agent loop, and the agent makes it while the chat goes on. If a turn fails with it, the last version that completed a turn returns.

`(live)` shows the changes, `(live :undo)` takes back the last one, `(live :save)` keeps them for later chats, and `(live :reset)` returns to the release. `--clean` starts without them.
