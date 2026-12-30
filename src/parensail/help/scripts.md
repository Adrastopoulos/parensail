# Scripts

Use Parensail without a chat.

```sh
parensail "Which tests cover the parser?"
parensail < question.txt
parensail eval '(count (file-seq (clojure.java.io/file "src")))'
```

- Only the final answer goes to the standard output. `--verbose` sends the cells and their results to the standard error.
- For an exact result, the agent can return a checked text directly.
- `--yes` runs cells without asking. Piped text is one prompt. It cannot answer a question, so what needs one does not run.
- `parensail eval FORM` runs one form in the sandbox without a model. `parensail repl` reads forms until `(exit)`.
- `--persist 8h` works for at most this time.

`parensail acp` serves an editor that speaks the Agent Client Protocol, over standard input and output.

The program ends with 0, with 1 after an error, and with 130 when it was stopped.
