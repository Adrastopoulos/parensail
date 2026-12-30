# Web

Read pages and search.

The sandbox has no network, so the core reads pages for the agent and asks you first. `(open "url")` reads one for you.

A search needs a server that you name:

```clojure
{:mcp {:finder {:url "https://example.org/mcp"}}
 :web {:search {:server :finder :tool "search"}}}
```

The tool gets `{:query "words"}`. `:arguments {:max 8}` beside `:tool` adds more. `:web true` and `:web {:search false}` allow reading only.

`(web/search "words")` sends your words to that server, so leave out what is confidential. `(web :on)` lets the agent search without asking until a reset, and `--allow-search` does so from the start. `(web :off)` turns searches off. `(sources)` shows the latest results.
