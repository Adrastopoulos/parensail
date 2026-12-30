# Editor

The keys in a chat.

| Key | What it does |
|---|---|
| `(` | Begins Clojure: your functions, the agent's and Parensail's own |
| Enter | Sends. A turn that runs gets the message with its next step |
| Ctrl+Enter | Sends now, also what is queued, and cuts off the reply that is being written. Enter on an empty line does the same |
| Alt+Enter | New line |
| Tab | Completes |
| Ctrl+Q | Queues a separate turn. Alt+Up takes it back |
| Esc | Closes a view or stops the turn. On an empty draft it restores the last message that waits |
| Ctrl+C | Clears the draft and stops the turn |
| Ctrl+D | Leaves, on an empty line |
| Ctrl+R | Searches earlier prompts |
| Ctrl+V | Attaches the image on the clipboard. A pasted or dragged path of an image does the same |
| Ctrl+O | Shows recent cells. Arrows select, PgUp and PgDn scroll |
| Ctrl+T | Changes how much of each cell you see |
| Shift+Tab | Changes the reasoning effort |
| Alt+Y, Alt+N, Alt+A | Allow once, refuse, allow this exact request for the session. Ctrl+Y and Ctrl+N work too |
| Ctrl+\ | Restarts the live code, also when nothing else responds |

## Screen

| Key | What it does |
|---|---|
| PgUp, PgDn | Scroll. Esc or Ctrl+Down returns to new output |
| Ctrl+F | Searches the visible conversation. Arrows select, Enter goes there, Esc returns |
| Alt+C | Copies the selection, the reply, the open panel or the line that was found |
| Mouse drag | Selects text. Esc or a click clears it, and new output waits below |
| Mouse wheel | Scrolls, also to extend a drag. Shift and drag usually selects with your terminal |

With `--no-mouse`, wheel and drag belong to the terminal. `:mouse false` in the settings keeps that, and `--mouse` overrides it. With `--inline`, output goes to the normal scrollback of the terminal, and the keys of this section have no effect.

`--trace quiet`, `--trace compact` and `--trace full` set how much of each cell a chat shows from its start.
