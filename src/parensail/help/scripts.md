# Scripts

Use Parensail from scripts, editors and other programs.

```sh
parensail "Which tests cover the parser?"
parensail < question.txt
parensail resume ID "Next message"
parensail eval '(count (file-seq (clojure.java.io/file "src")))'
```

Only the final answer goes to the standard output. `--verbose` sends the cells and their results to the standard error. Nobody can answer a question there, so what needs one does not run.

The program ends with 0, with 1 after an error, and with 130 when it was stopped.

## Without a settings file

`PARENSAIL_BASE_URL`, `PARENSAIL_MODEL`, `PARENSAIL_API_KEY` and `PARENSAIL_PROTOCOL` describe a model service. `PARENSAIL_PROVIDER` and `PARENSAIL_EFFORT` choose like the options with these names, and `PARENSAIL_CONFIG` names another settings file.

## Open chats

`parensail status` prints a line of JSON for each open chat. `state` is `idle`, `works`, `asks` (it waits for you), `silent` (it does not answer) or `unknown` (an older release). `quietSeconds` is the time since its last sign of work, and `question` is what it asks you.

Another program can send messages to a chat with the [Agent2Agent protocol](https://a2a-protocol.org) 1.0. Make a private folder with its name in the folder `peers` beside the saved chats. Each chat that you open then keeps a file there with its address and a token.

## Editors

`parensail acp` serves an editor that speaks the [Agent Client Protocol](https://agentclientprotocol.com).
