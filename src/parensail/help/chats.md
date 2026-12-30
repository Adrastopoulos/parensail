# Chats

Start a chat, go on with it later, and follow several.

`parensail` opens a chat in the current directory. What you type is a message, unless it starts with one of these:

| Start | What the line is |
|---|---|
| `/` | A command, such as `/model`. `/help` lists all, also in `parensail repl`. A path such as `/usr/bin/env` still begins a message |
| `!` | A shell line, such as `!git status`. It runs outside the sandbox with your rights and without a question. The agent gets the end of its output with your next message. Esc stops it |
| `(` | Clojure, in the REPL that the agent uses |

Words of a command are separated by spaces, and quotes keep words together: `/recall "rounding error" 40`. A message, a goal, a rule or a title at the end of a command needs no quotes.

In your home directory or above, a chat works in a private scratch folder instead. Files there stay.

## Go on later

- `parensail resume` opens the latest chat of this directory, and `parensail resume ID` any chat.
- `parensail chats --saved` lists the saved chats of all directories.
- In a chat, `/resume` changes to another one and `/new` starts an empty one.

A resumed chat has its conversation, but not the definitions of the REPL and not its approvals.

Saved chats contain prompts and results as plain text on your computer. `--no-history` keeps a chat in memory only.

## Several chats

`parensail chats` shows all open chats, those that wait for you first. Enter shows a question. There `y` allows it once and `n` refuses it. `q` leaves.

`parensail status` prints what each open chat does as a line of JSON, with its title, its directory and the start of its question or last answer. `parensail status --brief` prints only `id`, `state`, `quietSeconds`, `jobs` (how many run in the background) and `waiting` (whether it waits for your answer). A number is `null` if the chat does not say it.

Open chats can send each other messages. Ask the agent for it.

## Files and images

`@src/file` or `@"a file.txt"` in a prompt attaches the start of up to four files of the workspace. Paste an image, or drag it into the terminal.

## Long work

A goal keeps the agent at work, turn after turn, until it is reached:

```
/goal --check "bin/test" --hours 8 The new parser replaces the old one
```

The agent says when it is reached, and then the check decides: a shell line that must end with 0, or a Clojure form that must be true. Without a check, its word counts. `/goal` shows where it stands, as does the status line. Esc pauses, `/goal resume` goes on, and `/goal clear` forgets it. A goal stops after 50 turns, or `--turns N`. It survives a restart. It changes no permission, so a question waits for you.

`/persist 8h GOAL` works without you until the goal is reached or the time is over. What needs an answer from you does not run then.

When a chat gets long, a summary replaces its older messages for the model. `/compact` does that at once, and `/compact INSTRUCTIONS` tells what the summary must keep. The full conversation stays saved, and `/recall TEXT` searches it.
