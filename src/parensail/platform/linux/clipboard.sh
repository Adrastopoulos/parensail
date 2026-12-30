#!/bin/sh
# Writes the image on the clipboard into the file that the argument names.
need() { command -v "$1" > /dev/null || { echo "Install $2 to paste images."; exit; }; }
if [ -n "$WAYLAND_DISPLAY" ]; then need wl-paste wl-clipboard; wl-paste --type image/png > "$1"
elif [ -n "$DISPLAY" ]; then need xclip xclip; xclip -selection clipboard -target image/png -out > "$1"
else echo 'This session has no desktop and so no clipboard. Type the path of an image file instead.'; fi
[ -s "$1" ] || rm -f "$1"
