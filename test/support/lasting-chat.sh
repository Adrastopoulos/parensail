#!/bin/sh
# Runs examples/lasting-chat.sh for DIRECTORY twice, with stand-ins for tmux and parensail:
# lasting-chat.sh DIRECTORY STATUS-BEFORE STATUS-AFTER, where the second status counts once
# tmux has opened the chat. Prints how the second run opens it.
set -eu

state=$(mktemp -d)
trap 'rm -rf -- "$state"' EXIT
export XDG_STATE_HOME=$state

place=$1
rows=$2
after=$3
tmux() {
    [ "$1" = new-session ] || return 1
    rows=$after
    printf '%s\n' "$@"
}
parensail() { [ "$1" = status ] && printf '%s\n' "$rows"; }
sleep() { :; }

start() (set -- "$place" hello; . ./examples/lasting-chat.sh)
start > /dev/null
start
