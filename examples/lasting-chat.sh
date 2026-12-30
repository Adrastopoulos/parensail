#!/bin/sh
# Opens one chat in tmux, and the same chat again after a restart of the computer:
#
#   lasting-chat.sh DIRECTORY 'FIRST MESSAGE' [OPTION ...]
#
# It needs tmux and jq.
#
# The options go to parensail each time, for example --full. A turn that the restart
# cut off goes on by itself. Look at the chat with: tmux attach -t NAME, where NAME is
# the name of the directory. To begin with a new chat, delete the file that this
# script names at its first start.
#
# Let the computer run it at its start. It then has no variables of your shell, so
# config.edn must name a file with the key of the model service, not a variable.
# On Linux, write ~/.config/systemd/user/lasting-chat.service
#
#   [Service]
#   Type=oneshot
#   RemainAfterExit=yes
#   KillMode=process
#   ExecStart=%h/bin/lasting-chat.sh %h/my-project 'Begin with the open issues.'
#   [Install]
#   WantedBy=default.target
#
# and run: systemctl --user enable --now lasting-chat; loginctl enable-linger
#
# On macOS, write ~/Library/LaunchAgents/lasting-chat.plist. The chat opens when you log
# in. Without Interactive, macOS slows down everything that the chat runs.
#
#   <?xml version="1.0" encoding="UTF-8"?>
#   <plist version="1.0"><dict>
#     <key>Label</key><string>lasting-chat</string>
#     <key>ProgramArguments</key><array>
#       <string>/Users/me/bin/lasting-chat.sh</string>
#       <string>/Users/me/my-project</string>
#       <string>Begin with the open issues.</string>
#     </array>
#     <key>RunAtLoad</key><true/>
#     <key>AbandonProcessGroup</key><true/>
#     <key>ProcessType</key><string>Interactive</string>
#   </dict></plist>
#
# and run: launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/lasting-chat.plist
set -eu

PATH=$PATH:$HOME/.local/bin:/opt/homebrew/bin:/usr/local/bin
directory=$(cd "$1" && pwd -P)
message=$2
shift 2
# tmux does not take a dot or a colon in a name.
name=$(basename "$directory" | tr '.:' '__')
note=${XDG_STATE_HOME:-$HOME/.local/state}/lasting-chat/$name

# After a failure the window stays, so that you can read the reason in it.
open() { tmux new-session -d -s "$name" -x 120 -y 40 -c "$directory" parensail "$@" \; set-option remain-on-exit failed; }

if tmux has-session -t "=$name" 2> /dev/null; then echo "$name is open."; exit; fi
if [ -s "$note" ]; then open "$@" resume "$(cat "$note")"; exit; fi

mkdir -p "$(dirname "$note")"
# Fails here if this version of Parensail is too old to tell its open chats.
status=$(parensail status)
# A chat of another directory can move here, so this remembers all that are open.
before=$(printf '%s\n' "$status" | jq -r '.id')
# The message comes last, because all words after the options belong to it.
open "$@" --chat "$message"
for _ in $(seq 60); do
    sleep 1
    id=$(parensail status |
        jq -r --arg directory "$directory" 'select(.workspace == $directory) | .id // empty' |
        grep -vxF -e "$before" | head -1 || :)
    if [ -n "$id" ]; then
        echo "$id" > "$note"
        echo "$name has the chat $id. $note keeps that."
        exit
    fi
done
echo "The chat did not open. See: tmux attach -t $name" >&2
exit 1
