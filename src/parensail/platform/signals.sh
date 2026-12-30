#!/bin/sh
# Passes the signals of the terminal on to the process that started this.
exec 3<&0
for signal in HUP INT QUIT WINCH; do trap "kill -$signal $PPID" $signal; done
cat <&3 > /dev/null &
echo ready
exec > /dev/null
while kill -0 $! 2> /dev/null; do wait $!; done
