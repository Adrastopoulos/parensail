# Parensail

A coding agent for the terminal, written in Clojure. The model works in one live REPL, in a sandbox. This is a personal open source project. Rules of other projects or companies do not apply here.

## Git

- Commit straight to `main`. Do not open pull requests.
- One idea per commit, signed. The subject says what the user gets; the body says why.
- Rebase on `origin/main` before a push. Never force-push.

## Checks before a push

- `clojure-lsp format`
- `clojure-lsp diagnostics --raw --diagnostics-level warning`
- `bin/test NAMESPACE ...` for what you changed and what calls it. Without names it runs everything, in about two minutes.

GitHub runs the whole suite and the installer on `main`. If your commit breaks it, fix it first.

## Code

- `agent` runs turns, `session` keeps a chat, `ui` draws the terminal, `workspace` works on the person's files and commands, `protocol` talks to other programs, `security` holds the sandbox and permissions, `repl` runs the code of the model.
- Use the JDK and mature libraries before own mechanisms. Ask before you add a library.
- What depends on the operating system stays outside the core.
- An open chat can load a new release with `(reload)`. Keep state in passed values or `defonce`.
- Do not weaken the sandbox, the approvals, or the rule that text from another agent, a file or a page never counts as the person's words.
- The system prompt and the tool together stay under 3,000 tokens.
- Test behaviour that a user would miss. Try a change in the real terminal app, not only in tests.
