# MCP servers

Give the agent the tools of other programs.

```clojure
{:mcp {:notes {:command "notes-server" :args ["--stdio"]}
       :tracker {:url "https://example.org/mcp" :token-env "TRACKER_TOKEN"}}}
```

A server with `:command` runs with the rights of your account. One with `:url` is reached over HTTP. `:enabled false` skips an entry.

`:mcp-file` names a JSON file with `mcpServers`, as other programs have it, by an absolute path or one from `~/`. Its servers and its `!command` headers also run with the rights of your account. Entries in `:mcp` win.

## Keys and sign-ins

- `:token-env` names a variable with a bearer token.
- `:api-key-env` names a variable with a key for the header `x-api-key`.
- `:headers` maps each header to a shell command that prints its value, for example `{"x-api-key" "cat ~/.config/parensail/search-key"}`.
- A server with OAuth needs no entry: `(login "name")` signs you in. One without automatic registration takes `:oauth {:client-id "…" :client-secret-env "NAME" :scope "a b" :port 3000}`, and `:redirect-uri` if that is fixed.

## Tools

`(mcp/tools server)` lists the tools of a server, and `(mcp/tools server "name")` shows what one takes. The list is kept until a reset, a new connection or a change of the server. `(mcp/tools server {:refresh true})` reads it again.

The first look at a server asks you, and Alt+A allows it for the session. That does not allow its tools. `:trust true` in an entry runs all of them without asking, and `:trust ["tool"]` only those that it names.
