# Hooks

Run your own code when something happens in a chat.

`:hooks-file` in the settings names a file with Clojure beside them. It runs with the rights of your account. Its last value is a map of functions, all optional. `(status)` lists what is active, and `(reload)` reads the file again. [`examples/hooks.clj`](https://github.com/gabeql/parensail/blob/main/examples/hooks.clj) shows each one.

Each function gets a map with `:session`, `:workspace`, `:saved?`, `:agent?` (true for a helper agent) and these functions:

- `(note! text)` tells the model with its next result or prompt.
- `(tell! text)` does so too, and starts a turn.
- `(notice! text)` shows you a line.
- `(mcp "server" "tool" {...})` calls a tool of a server in the settings.

## The functions

- `:before-call` also gets `:function` and `:args` of a call by the model. A cell is `"repl"` with its code, and a new helper is `"agent/spawn"`. It returns why the call must not run and what to do instead, or nil. If the hook fails or takes 10 seconds, the call does not run.
- `:on-message` gets `:role` and `:content` of each prompt and answer. Nothing waits for it.
- `:on-waiting` is called once when the chat has waited a minute for you. `:reason` is `"question"`, `"done"` or `"failed"`, and `:text` has the question, the last answer or the error. It is not called while work runs in the background.
- `:beside` runs beside the chat from its start, and can loop and sleep. It is interrupted at the end, and starts again after `(reload)` and in another directory.
- `:functions {"space/name" {:usage "(space/name x) …" :invoke f}}` are functions for the model and you. `f` gets the map and then the arguments.
- `:memory` adds a store of facts.

## A store of facts

`:memory {"shared" {...}}` adds a store under a name of your choice. Its functions get the map, and then:

| Function | Gets | Returns |
|---|---|---|
| `:find` | words and a limit | facts |
| `:list` | a limit | facts |
| `:save` | a fact | its new ID, if there is one |
| `:correct` | an ID and a fact | its new ID, if there is one |
| `:forget` | an ID | |

Only `:find` is required. A fact is `{:id … :text … :sources …}`. The store gets a fact only with `(memory/save "…" {:scope "shared"})`, and the words of each `(memory/find "words")`. With `:with-prompts true` it also gets each prompt, and up to 6 facts that match come with it.

A store has 10 seconds to answer, and 3 before a prompt. With `--no-history` it gets nothing. [`examples/shared-memory.clj`](https://github.com/gabeql/parensail/blob/main/examples/shared-memory.clj) connects one.
