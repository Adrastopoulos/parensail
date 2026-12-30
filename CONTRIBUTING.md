# Contributing

[AGENTS.md](AGENTS.md) explains the architecture, the guardrails and the Clojure conventions. They apply to people and agents.

## Setup

JDK 25 or newer and the Clojure CLI are required. `bin/parensail` runs the checkout, and `./install.sh` installs it.

Linux also needs Bubblewrap 0.8 or newer and an AppArmor profile for the sandbox, so Ubuntu 24.04 or Debian 13 or newer. This prints the one `sudo` command that adds what is missing, and nothing if the machine is ready:

```sh
sh src/parensail/platform/linux/check.sh
```

Run it again after a change of `src/parensail/platform/linux/apparmor`.

## Checks

Run these before you commit. `bin/check [NAMESPACE ...]` does the first three or four in one step:

| Check | Command |
|---|---|
| Format | `clojure-lsp format` |
| Lint | `clojure-lsp diagnostics --raw --diagnostics-level warning` |
| Tests of some namespaces | `bin/test parensail.session.core-test integration.turn-test` |
| All tests | `bin/test` |
| Model of what keeps a turn going, in `test/model` | `bin/model` |
| Official kit of the Agent2Agent protocol, with git and [uv](https://docs.astral.sh/uv/) | `bin/a2a-kit` |

## Tests

- Run the tests of what you changed and of what calls it. Warnings of the linter count as failures.
- Test what a user or another program can observe, at the strongest boundary that is practical. Do not test wording, private functions or wiring.
- Include the failure: a process that ends, a file that is cut off, a server that does not answer, a person who stops the work.
- Wait for an event, not for a time. Where only a time can end a wait, say what is waited for.
- Each test file runs in its own process, because tests replace global definitions.
- A new way to wait in a turn belongs into the model, with what ends the wait.
- Try a change of the interface in a real terminal. `support.emulator` in `test` sends keys to it and reads its cells.

## Commits

- Make one change in each commit, and keep unrelated cleanup out.
- Open a pull request for one change. GitHub checks the title, code, tests and installer. Rebase on `main` before merging.
- Write a [Conventional Commit](https://www.conventionalcommits.org/en/v1.0.0/) title of at most 72 characters. Say what changes, for example `fix(chat): keep the draft when the interface restarts` or `feat(cli): list open chats`. Use `!` for an incompatible change and end the description with `BREAKING CHANGE:` and the steps to upgrade.
- Squash the pull request with its title and description. The title goes into the release notes.

## Prose

These rules apply to messages, help texts, docstrings, comments and commits.

- Write short, complete sentences with common words. Put one fact in a sentence.
- Use the same word for the same thing.
- An error says what failed and why, and then what to do.
- Leave out decoration, praise and claims that the code does not show.

## Release

[git-cliff](https://git-cliff.org/) reads the commits since the last release. A feature or an incompatible change advances the middle number before 1.0. Other changes advance the last number. Chats of every release open in all later ones, and `test/samples` guards that.

1. From a full clone at the current `main`, check that the tests passed. Run `bin/release` with git-cliff 2.14.2 and Git signing set up. It computes the version, signs the tag and pushes it.
2. [Release](.github/workflows/release.yml) builds and installs each archive on a clean machine, signs the build provenance and makes a draft with notes from the commits. Check the upgrade instructions and the three archives.
3. Publish the draft as the latest release. `site/install` finds it and GitHub checks the public installation on all three platforms.

To take back a bad release, mark the one before as the latest with `gh release edit v0.1.0 --latest`, or if there is none, turn it into a draft again with `gh release edit v0.1.0 --draft`. Installed copies stay as they are until the next release, so publish a repair soon.

`bin/build DIRECTORY` builds the same for your own platform, with JDK 25 and its `jlink`. On Linux, `jlink` also needs `objcopy` from the package `binutils`.
