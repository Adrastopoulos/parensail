# Code navigation

Find declarations, uses and problems with language servers.

- `(code/references "path" 12 "name")` finds the uses of a name in line 12. `code/definition` and `code/implementations` take the same. A last argument 2 means the second occurrence in the line.
- `(code/symbols "Order")` searches declarations by name.
- `(code/outline "path")` and `(code/problems "path")` show one file.

A `:note` in the result says that it is incomplete. `{:from n}` continues a long one.

TypeScript, Python, Go and Clojure work offline, with the servers that you have installed. Kotlin and Rust ask to run outside the sandbox, because their builds need your account.

`:language-servers` in the settings changes a command or adds a server:

```clojure
{:language-servers {:clojure {:command ["/path/clojure-lsp"]
                              :extensions ["clj"]}}}
```
