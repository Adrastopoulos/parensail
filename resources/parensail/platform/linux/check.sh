#!/bin/sh
# Tests what Parensail needs from Linux. install.sh runs this. It changes nothing.
profile=$(cd "$(dirname "$0")" && pwd -P)/apparmor
installed=/etc/apparmor.d/parensail

packages=
need() { if ! command -v "$1" > /dev/null 2>&1; then packages="$packages $2"; fi; }
need bwrap bubblewrap
need aa-exec apparmor
need git git
need perl perl

command=
if [ -n "$packages" ]; then command="apt-get install -y$packages && "; fi
if [ -n "$command" ] || ! cmp -s "$profile" "$installed" || ! aa-exec -p parensail -- true 2> /dev/null; then
    echo 'Parensail runs commands in a sandbox of Bubblewrap and AppArmor. Prepare this machine once with:' >&2
    echo "    sudo sh -c '${command}install -m 644 \"$profile\" $installed && apparmor_parser -r $installed'" >&2
    exit 1
fi
if ! aa-exec -p parensail -- bwrap --unshare-all --unshare-user --disable-userns --ro-bind / / true; then
    echo 'Bubblewrap cannot start here. A container must allow user namespaces, and Bubblewrap must be 0.8 or newer.' >&2
    exit 1
fi
