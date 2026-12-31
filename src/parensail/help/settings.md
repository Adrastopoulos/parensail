# Settings

The settings file, and what each entry does.

The file is `~/.config/parensail/config.edn`. The first start writes it with a model service and web search. `(setup)` in a chat and `parensail setup` change the services later, and keep your comments and all other entries. An option on the command line wins over the file.

```clojure
{:provider :work
 :providers {:work {:protocol :anthropic-messages
                    :base-url "https://example.org/v1"
                    :api-key-env "WORK_KEY"
                    :model "model-id"}}
 :mcp {:tracker {:url "https://example.org/mcp" :token-env "TRACKER_TOKEN"}
       :notes {:command "notes-server" :args ["--stdio"]}}
 :agents {:limit 8}}
```

| Entry | What it does |
|---|---|
| `:provider` `:model` `:effort` | Choose the service, the model and the reasoning effort |
| `:providers` | The model services, see below |
| `:context-windows` | `{"model-id" 128000}`, for a model whose service does not tell its window |
| `:prices` | `{"model-id" {:input 3 :output 15 :cache-read 0.3}}`, dollars for a million tokens. `(status)` then shows what a chat costs |
| `:mcp` | MCP servers, see below |
| `:mcp-file` | A JSON file with `mcpServers`, as other programs have it. `${NAME}` in it is a variable of the environment or of the `.env` file beside it. Entries in `:mcp` win |
| `:plugins` | `["~/.agents/plugins/devtools"]`, the folders of [Agent Plugins](https://agent-plugins.org), see below |
| `:web` | `{:search {:server :finder :tool "search"}}` names the MCP server for web searches. `true` allows reading pages only |
| `:agents` | `{:limit 8}` sets how many helper agents run at a time |
| `:full` | `true` starts each chat as `--full` does |
| `:executables` `:home-paths` | Programs, and paths of your home, that the sandbox can read |
| `:policy-file` `:hooks-file` `:init-file` | Your own Clojure, by the name of a file beside the settings: a policy, hooks, and functions for the REPL in the sandbox |
| `:permissions` | Rules for what runs, what asks and what never runs, see the page permissions |
| `:commands` `:agents` `:memory` `:peers` `:mouse` | `false` turns off commands outside the sandbox, helper agents, the memory of projects, messages between chats, or the mouse |
| `:language-servers` | `{:clojure {:command ["/path/clojure-lsp"] :extensions ["clj"]}}` changes or adds one |
| `:command-timeout-seconds` | Ends a command that takes longer. Without it there is no limit |

## Model services

`:protocol` is `:openai-chat`, `:openai-responses` or `:anthropic-messages`. `:base-url` includes the version. The key comes from the variable `:api-key-env` or the file `:api-key-file`.

`:sign-in :openrouter` uses your account there in place of a key. For another service with OAuth and PKCE it is a map with `:authorization-endpoint`, `:token-endpoint`, `:scope`, `:client-id` and, for a fixed address, `:port` or `:redirect-uri`.

A service that speaks more than one protocol, such as a gateway, has `:routes` for the models that need another one:

```clojure
{:gateway {:protocol :openai-chat
           :base-url "https://example.org/v1"
           :routes [{:models "claude-*" :protocol :anthropic-messages}
                    {:models "gpt-*" :protocol :openai-responses}]}}
```

`*` matches any characters. The first matching route wins. The model list and all other models use the service protocol. A route shares the service sign-in, so its `:base-url` can change the path but not the scheme, host or port.

`:list` is the address of the model list below `:base-url`, if it is not `/models`. A gateway can have a second list at `"/models?client_version="`. It also tells the context window and the effort levels of each model, and which models have persistent reasoning. `--persist` uses that for a model with the protocol `:openai-responses`.

If you used `:responses-url`, remove it. Put that address in `:base-url` on the `:openai-responses` route for those models. Set `:list` to `"/models?client_version="` if your gateway offers that list.

## Web search

If your search server returns HTTP 429, the chat tells you immediately and pauses requests to that server for one minute. It does not wait or retry. You can still read pages and use other servers.

To allow the same query to go to a second server on that response, name both in `:mcp` and set `:web` like this:

```clojure
{:search {:server :finder :tool "search"}
 :fallback {:server :other :tool "find"}}
```

Each search needs permission for its destination. A refusal, an empty result or a sign-in problem never sends the query elsewhere.

## Plugins

An [Agent Plugin](https://agent-plugins.org) is a folder with a `plugin.json`, made for any agent that knows the standard. Name the folder in `:plugins`. The chat then has its skills and its MCP servers, which are called `PLUGIN:SERVER`. The sandbox can read the folder.

Name only plugins that you trust. The programs of their MCP servers run with the rights of your account. Their calls ask as those of any other server.

Parensail does not run the hooks of a plugin, so do not rely on one that should prevent something. It says at the start of a chat which part of a plugin is wrong and was left out.

## MCP servers

Parensail speaks the [Model Context Protocol](https://modelcontextprotocol.io). A server with `:command` runs with the rights of your account.

- `:token-env` names a variable with a bearer token, and `:api-key-env` one for the header `x-api-key`. `:headers` maps a header to a shell command that prints its value.
- `(login "name")` signs in to a server with OAuth. One without automatic registration takes `:oauth {:client-id "…" :client-secret-env "NAME" :scope "a b" :port 3000}`.
- `(mcp)` lists the servers and their sign-in status.
- `:trust true` runs all tools of a server without asking, and `:trust ["tool"]` those that it names. `:enabled false` skips the server.
