# Services and sign-in

Connect model services, choose a model, and see what a chat costs.

The first start asks for a service. It offers what it finds first: a key in your environment, or a model server on this computer. `(setup)` in a chat, or `parensail setup` before one, adds another service, signs in again, changes the model or removes a service.

`parensail models` lists the models of the service. `--model ID`, `--provider NAME` and `--effort LEVEL` choose for one start. `(model "id")` and `(effort "high")` choose in a chat.

## A service in the settings

```clojure
{:provider :work
 :model "model-id"
 :providers {:work {:protocol :anthropic-messages
                    :base-url "https://example.org/v1"
                    :api-key-env "WORK_KEY"}}}
```

- `:protocol` is `:openai-chat`, `:openai-responses` or `:anthropic-messages`.
- `:base-url` includes the version in its path.
- `:api-key-env` names a variable with the key. `:api-key-file` names a file beside the settings that has only the key. Without either, no key is sent.

## A service in the environment

`PARENSAIL_BASE_URL`, `PARENSAIL_MODEL` and, if needed, `PARENSAIL_API_KEY` and `PARENSAIL_PROTOCOL` describe a service without a file. `PARENSAIL_PROVIDER` and `PARENSAIL_EFFORT` choose like the options with these names.

## Sign in with your browser

`:sign-in :openrouter` uses your account there in place of a key. For another service with OAuth and PKCE, `:sign-in` is a map with `:authorization-endpoint`, `:token-endpoint`, `:scope` and the `:client-id` that you registered there. `:port` or `:redirect-uri` is for a service that wants a fixed address.

`(login)` lists all sign-ins, also those of MCP servers. `(login "name")` opens the browser, and `(logout "name")` forgets one. Sign-ins stay in private files, or in memory with `--no-history`.

## Context windows

`:context-windows {"model-id" 128000}` tells the window of a model that the service does not name. It can stand at the top of the settings or in one service. If nothing tells the window, the chat says so and assumes 128000 tokens, until the service refuses a request as too long.

## Prices

`:prices {"model-id" {:input 3 :output 15 :cache-read 0.3}}`, in the same places, are dollars for a million tokens. `(status)` then shows what a chat costs. `:cache-write` and `:cache-write-long` (one hour) are optional. A cache price that is missing counts as input.

## Responses API

`:responses-url "https://example.org/v1/alternate"` is for a gateway that also serves the Responses API. Parensail then reads the effort levels and the window of each model there, and long tasks use persistent reasoning if the model has it.
