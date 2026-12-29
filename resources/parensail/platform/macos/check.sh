#!/bin/sh
# Tests what Parensail needs from macOS. It changes nothing.
if [ ! -x /usr/bin/sandbox-exec ]; then
    echo 'Parensail needs /usr/bin/sandbox-exec, which this macOS does not have.' >&2
    exit 1
fi
if ! xcode-select -p > /dev/null 2>&1; then
    echo 'Parensail needs the Git of the Command Line Tools. Install them with: xcode-select --install' >&2
    exit 1
fi
