# Chats

Start, resume and find chats, and what a chat keeps.

`parensail` opens a chat in the current directory. `parensail "Explain this project"` gives one answer and ends. With `--chat` the prompt opens a chat as its first message.

A line that starts with `(` runs as Clojure in the REPL that the agent uses. Any other line is a message. `(help)` lists the functions that control Parensail.

## Go on with a chat

- `parensail resume` opens the latest chat of this directory.
- `parensail resume ID` opens any chat. It works in the current directory; `-C DIR` chooses another one.
- `parensail resume ID "Next message"` gives one answer in that chat. With `--chat` it opens the chat with this message.
- `parensail chats --saved` lists the saved chats of all directories.
- In a chat, `(resume "id")` changes to another one, `(new-chat)` starts an empty one, and `(history "id")` reads one without leaving yours.

A resumed chat has its conversation, but not the definitions of the REPL and not its approvals. `(cd "dir")` keeps the conversation too, with a new REPL.

## See what open chats do

`parensail chats` shows all open chats on one screen, those that wait for you first. Enter shows a question with its whole command and its folder. There `y` allows it once and `n` refuses it. `q` leaves.

`parensail status` says the same for scripts, in one line of JSON for each chat:

- `state` is `idle`, `works`, `asks` (it waits for you), `silent` (it does not answer) or `unknown` (an older release).
- `quietSeconds` is the time since its last sign of work.
- `title`, `question` and `said` name the chat, what it asks you, and how its last answer begins.

## Where a chat works

A start in your home directory or above opens a private scratch folder instead. Files there stay.

## Attach files and images

`@src/file` or `@"a file.txt"` in a prompt attaches up to four files of the workspace, each up to 4 KiB and 100 lines. The copies stay with the saved chat. Hidden files, links, files that look like credentials, and binary data are not attached. Nothing is attached with `--ask`, from piped input, or after a live change.

`--image FILE` attaches an image to a prompt on the command line. In a chat, paste or drag it.

## Long chats

At 70% of the model's context window, the model writes a summary in the background. It replaces the older messages between two turns, or at 80% of the window. Your own words and those of other agents stay beside it as quotes, and the latest exchange stays whole. After more than three summaries within 20 minutes the chat warns you and goes on with quotes only.

`(context)` shows what was replaced. `(recall "text")` searches the full conversation, which stays saved.

An image counts as 6400 characters, and a request has up to 100 images.

## Private work

Saved chats contain prompts and results as plain text on your computer. `--no-history` keeps a chat in memory only.
