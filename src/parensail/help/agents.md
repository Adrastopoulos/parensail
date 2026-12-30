# Agents

Helper agents, long tasks, and messages between chats.

## Helpers

The agent can give a part of its work to helper agents. A helper that only reads works in the same directory. One that writes gets a worktree and a branch of its own. `:agents {:limit 8}` in the settings sets how many run at a time.

## Long tasks

`(persist "8h" "goal")` works without you until the goal is reached or the time is over. `parensail --persist 8h "goal"` does the same from the command line. Nobody can answer a question then, so what needs one does not run.

## Messages between chats

Open chats can send each other messages.

- `(peer/list)` shows the other chats.
- `(peer/send "id" :act "text")` starts a turn there and gets an answer.
- `(peer/send "id" :know "text")` leaves a note that waits for the next turn.
- `(peer/attention)` shows and sets what may wake a chat.

A message and its answer survive a crash of either chat. Leaving a chat ends its open messages. After 50 messages in a row without a word of yours, the next one is refused. `:peers false` in the settings turns messages off.

The messages use the Agent2Agent protocol 1.0, on this computer only. Another program with this protocol can send too: make a private folder `NAME` in the folder `peers` beside the saved chats. Each chat that you open then keeps a file there with its address and a token for `NAME`.
