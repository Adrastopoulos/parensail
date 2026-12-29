#!/bin/sh
# Tests what Parensail needs from macOS. install.sh runs this.
if [ ! -x /usr/bin/sandbox-exec ]; then
    echo 'Parensail needs /usr/bin/sandbox-exec, which this macOS does not have.' >&2
    exit 1
fi
