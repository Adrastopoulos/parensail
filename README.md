# Parensail

A coding agent for the terminal that works in a live Clojure REPL and can change its own running code.

Most coding agents give the model a list of tools. Parensail gives it one: a persistent REPL in your project. The model reads files, edits them, runs commands and computes over the results with ordinary code, and what it defines stays there for the next step. You type in the same REPL. You do not need to know Clojure to use it: write what you want in plain words.

## What is different

- **One REPL that you share.** A line that starts with `(` runs as code in the REPL of the model. Both of you see the same definitions. A line that starts with `!` runs in your shell, and one that starts with `/` is a command such as `/model`.
- **It can rebuild itself while it runs.** Ask it to change its commands, its terminal or its agent loop. `/live` shows the changes, `/live undo` takes the last one back, and `/live save` keeps them. If a change breaks a turn, the last working version returns.
- **The operating system draws the line.** Code of the model runs in a sandbox. It can write only in your project and in a temporary home, and it has no network.
- **Approvals that code cannot fake.** The part of Parensail that can change never decides about access. What leaves the sandbox needs a key press from you, or a permission that you gave before.
- **Your models.** It speaks the OpenAI Chat, OpenAI Responses and Anthropic Messages protocols, to a hosted service or to a server on your computer.

It also has saved chats, side questions, background jobs, helper agents, web search, MCP servers, code navigation by language servers, skills and `AGENTS.md` files. `/help` lists the commands.

## Install

```sh
curl -fsSL parensail.org/install | sh
```

It runs on Macs with Apple silicon, and on Linux with x86-64 or ARM64 (Ubuntu 24.04 or newer, Debian 13 or newer). Nothing else has to be installed first. On Linux, the first start prints one command that prepares the sandbox.

The [script](site/install) puts Parensail in `~/.local/share/parensail` and the command `parensail` in `~/.local/bin`. The same line updates it, and open chats go on. Each archive has a checksum, which the script compares, and an [attestation](https://docs.github.com/en/actions/concepts/security/artifact-attestations) of the commit that it was built from: `gh attestation verify parensail-macos-arm64.tar.gz --repo gabeql/parensail`.

## Start

```sh
cd my-project
parensail
```

The first start asks for a model service and a model. What it finds on your computer comes first: a key in `ANTHROPIC_API_KEY`, `OPENAI_API_KEY` or `OPENROUTER_API_KEY`, or Ollama or LM Studio while they run. You can also type a key, sign in to OpenRouter with your browser, or give any other address that speaks the API of OpenAI or Anthropic.

`/setup` in a chat adds another service, changes the model, signs in again or removes a service. Before a chat, `parensail setup` does the same. The answers are in `~/.config/parensail/config.edn`, which you can also edit yourself. `/setup` keeps your comments and all other entries.

`parensail --help` lists the commands and options, and `parensail help` the pages of [the manual](src/parensail/help).

## The sandbox

You can try it without a model:

```console
$ parensail eval '(reduce + (map :n [{:item "sail" :n 3} {:item "rope" :n 5}]))'
8
$ parensail eval '(spit "/tmp/outside.txt" "x")'
parensail: Execution error (FileNotFoundException) at java.io.FileOutputStream/open0 (FileOutputStream.java:-2).
/tmp/outside.txt (Operation not permitted)
```

On Linux the reason in the last line is different, because there the file and its directory do not exist for the code.

How much it may do without asking is up to you:

| Mode | Code in the sandbox | Commands and tools outside |
|---|---|---|
| `--ask` | asks for each cell | asks |
| default | runs | asks, unless you allowed it |
| `--auto` | runs | blocked, unless you allowed it |
| `--full` | runs | runs with the rights of your account |

`--full` is not a sandbox. Saved chats contain your prompts and the results as plain text on your computer. `--no-history` keeps a chat in memory only.

The example [lasting-chat.sh](examples/lasting-chat.sh) opens a chat again after a restart of the computer.

## Contributing

[AGENTS.md](AGENTS.md) explains the architecture and its rules. [CONTRIBUTING.md](CONTRIBUTING.md) has the setup, the checks and the style.

## License

[MIT](LICENSE)
