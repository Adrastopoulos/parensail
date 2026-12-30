#!/bin/sh
# Pauses the processes with these numbers, and waits until they stand still.
kill -STOP "$@" 2> /dev/null
all=$(IFS=,; echo "$*")
for look in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20; do
  ps -o stat= -p "$all" | grep -qv '^[TZ]' || exit 0
  sleep 0.02
done
