# Files and jobs

Functions for files, commands and background work, for the agent and for you.

## Files

- `(file/view)` shows the workspace: small files whole, parts of large ones, and up to four subfolders. `(file/view "a" "b")` shows only these.
- `(file/lines "path" 10 40)` reads a range of lines.
- `(file/edit {"a" [["old" "new"]] "b" [["was" "now"]]})` checks all matches before it writes. Files are replaced one by one, so a change by another program can stop a later one.
- `(diff)` shows what changed, and `(changes)` what this chat did.

## Commands

- `(sh! "make test")` returns the output, and an error ends the cell.
- `(host/run "command")` runs outside the sandbox, with your approval.
- `(json/read-str text)` reads JSON.

## Jobs

`(job/start "shell line")` runs in the background, in the sandbox unless you add `{:host true}`. The agent goes on when a job ends.

`(jobs)` lists jobs, `(jobs "id")` shows the output of one, and `(stop-job "id")` ends it. `(stop)`, another directory and the end of the chat end all jobs.
