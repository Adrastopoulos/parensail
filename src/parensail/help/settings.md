# Settings

The settings file, and which page explains each entry.

The file is `~/.config/parensail/config.edn`. `--config FILE` or the variable `PARENSAIL_CONFIG` names another one. `(setup)` in a chat and `parensail setup` write the entries for model services, and keep your comments and all other entries.

```clojure
{:provider :local
 :model "model-id"
 :providers {:local {:protocol :openai-chat
                     :base-url "http://localhost:8000/v1"}}
 :agents {:limit 8}}
```

An option on the command line wins over the file.

| Entry | Page |
|---|---|
| `:provider` `:model` `:effort` `:providers` `:context-windows` `:prices` | services |
| `:web` | web |
| `:mcp` `:mcp-file` | mcp |
| `:full` `:executables` `:home-paths` `:policy-file` | permissions |
| `:guidance-dir` | instructions |
| `:hooks-file` | hooks |
| `:memory` | memory |
| `:agents` `:peers` | agents |
| `:language-servers` | code |
| `:mouse` | editor |

`parensail help services` shows a page, and so does `(help "services")` in a chat.

## Entries without a page

- `:init-file` names a file with Clojure beside the settings. It runs in the sandbox before the first cell, so you and the agent have its functions. Opening a chat does not run it.
- `:command-timeout-seconds` ends each `project/run` and `host/run` that takes longer. Without it they have no limit.
