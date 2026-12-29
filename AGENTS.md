# Repository guidelines

## Purpose

Parensail is a coding agent for the terminal, written in Clojure. The model has one tool: a persistent Clojure REPL, in which it reads, changes and checks a project. The person types in the same REPL and shares its definitions. The application can change its own running code, and undo the change.

Principles that decide between two designs:

- **One REPL, not many tools.** A new ability is a function with a usage text. It is not a new tool or a new sentence in the system prompt.
- **The person decides.** Only the person's own keys widen access. Text from a file, a page, a server or another agent never counts as the person's words.
- **A chat survives.** A crash of the interface, a stopped command, a failing provider or a new release does not lose the conversation or what the REPL has defined.
- **Boundaries belong to the operating system.** Code of the model is untrusted. Processes and the sandbox confine it, not checks in the REPL.
- **Small.** Prefer the JDK and Clojure, then a mature library, then own code. Do not add an option for a case that nobody has.

## Architecture

| Process | Starts in | Role |
|---|---|---|
| Launcher | `bin/parensail` | Starts the core, and starts it again after a release that needs a new process |
| Core | `parensail.main`, `parensail.server` | Owns the terminal, the chat, credentials, the network and every decision |
| Live image | `parensail.image.main` | Runs the interface and the agent loop. Can be redefined while it runs. Has no workspace, credentials, network or writable directory |
| Worker | `parensail.repl.worker` | Runs the code of the model and the person in the sandbox: the workspace, and no network |

The namespaces follow the responsibility:

- `agent`: turns, context, helper agents, background jobs, guidance.
- `session`: one chat with its history, images and memory.
- `ui`: the interface. `ui.glass` is the core's side of the terminal.
- `workspace`: files, Git, commands and web pages for the person's project.
- `protocol`: links to other processes and programs, such as ACP, A2A and MCP.
- `security`: sandbox, permissions, grants and policy.
- `provider`: model endpoints. Each wire protocol has one adapter.
- `platform`: what depends on the operating system.
- `commands/<section>/<command>.clj`: one function of the application in each file.

## Guardrails

- The core treats the live image and the worker as untrusted. Check the shape and the size of each message. Never evaluate it, and never read it as Clojure forms. Use JSON or EDN.
- After a live change, an operation that widens access or shows other data needs a key of the person. Decide this in `server`, not in the interface.
- A live change runs first in a separate process. If a turn with it fails, the last definitions that completed a turn return.
- `(reload)` loads a new release into the running process. Keep state in passed values or in `defonce`, and read the shape that the previous release left.
- Save before you act or answer. Saved chats are append-only, and a reader accepts an incomplete last record.
- After a crash, do not repeat an action that may have had an effect. Mark it, so that somebody can check it.
- Keep credentials in the core. They do not appear in saved chats, errors, printed values or logs.
- Do not wait without a limit for another process, and do not let one wait block the person's input.
- Do not change what was already sent to the model during a chat. Providers reuse the common start of requests.
- The system prompt and the tool stay below 3,000 tokens together.
- Only `platform` asks which operating system it runs on. Each system has one namespace there with the same functions.

## Clojure

- Give each namespace one responsibility and a docstring that states it. Do not create `util` or `helpers`.
- Prefer pure functions over data. Keep effects at the edge, and end the name of a function with an effect in `!`. Predicates end in `?`.
- Destructure maps in the argument list. Pass a map instead of a fifth argument.
- Keep vars private unless another namespace needs them.
- Throw `ex-info` with a message that the person can act on. Put data for the caller in the map.
- Use virtual threads for work that waits. An interrupt is a stop, so do not swallow it.
- A docstring states the contract. A comment gives a reason that the code cannot show. Leave out comments that repeat the code.
- Do not leave a TODO, a stub or a partial implementation.

## Development

JDK 25 or newer and the Clojure CLI are required. `bin/parensail` runs the checkout, and `./install.sh` installs it.

| Check | Command |
|---|---|
| Format | `clojure-lsp format` |
| Lint | `clojure-lsp diagnostics --raw --diagnostics-level warning` |
| Tests of some namespaces | `bin/test parensail.session.core-test parensail.turn-test` |
| All tests | `bin/test` |

- Run the tests of what you changed and of what calls it. Warnings of the linter count as failures.
- Test what a user or another program can observe, at the strongest boundary that is practical. Do not test wording, private functions or wiring.
- Include the failure: a process that ends, a file that is cut off, a server that does not answer, a person who stops the work.
- Wait for a condition, not for a time. A test must pass on a busy computer.
- Each test file runs in its own process, because tests replace global definitions.
- Try a change of the interface in a real terminal. `parensail.emulator` in `test` sends keys to it and reads its cells.

## Commits

- Make one change in each commit, and keep unrelated cleanup out.
- Write an imperative title of at most 72 characters that says what the user gets, for example `Continue a chat after the interface restarts`. Add a body if the reason is not obvious.
- Rebase instead of merging.

## Prose

These rules apply to messages, help texts, docstrings, comments and commits.

- Write short, complete sentences with common words. Put one fact in a sentence.
- Use the same word for the same thing.
- An error says what failed and why, and then what to do.
- Leave out decoration, praise and claims that the code does not show.
