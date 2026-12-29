#!/bin/sh
# Tests what Parensail needs from Linux. It changes nothing.
profile=$(cd "$(dirname "$0")" && pwd -P)/apparmor
installed=/etc/apparmor.d/parensail
name=$(sed -n 's/^profile \(parensail-[0-9]*\) .*/\1/p' "$profile")

fail() {
    printf '%s\n' "$@" >&2
    exit 1
}

case $(uname -m) in
    x86_64 | aarch64) ;;
    *) fail "Parensail runs on x86-64 and ARM64 processors. This one is $(uname -m)." ;;
esac
if [ "$(cat /sys/module/apparmor/parameters/enabled 2> /dev/null)" != Y ]; then
    fail 'The kernel of this machine has AppArmor turned off. The sandbox of Parensail needs it.' \
        'Start the kernel with the parameters apparmor=1 security=apparmor. In a container, the host decides this.'
fi

packages=
need() { if [ ! -x "$1" ]; then packages="$packages $2"; fi; }
need /usr/bin/bwrap bubblewrap
need /usr/bin/aa-exec apparmor
need /usr/sbin/apparmor_parser apparmor
need /usr/bin/git git
need /usr/bin/ssh-keygen openssh-client
# A minimal system has a Perl without these modules.
perl -MDigest::SHA -MMIME::Base64 -e 1 2> /dev/null || packages="$packages perl"

command=
if [ -n "$packages" ]; then
    command -v apt-get > /dev/null || fail "Install these programs first, under the names that this system gives them:$packages."
    command="apt-get update && apt-get install -y$packages && "
fi
if [ -n "$command" ] || ! cmp -s "$profile" "$installed" || ! aa-exec -p "$name" -- true 2> /dev/null; then
    fail 'Parensail runs commands in a sandbox of Bubblewrap and AppArmor. Prepare this machine with:' \
        "    sudo sh -c '${command}install -m 644 \"$profile\" $installed && apparmor_parser -r $installed'"
fi
if ! aa-exec -p "$name" -- /usr/bin/bwrap --unshare-all --unshare-user --disable-userns --ro-bind / / /bin/true; then
    fail 'Bubblewrap cannot start here. It must be version 0.8 or newer, and a container must allow user namespaces.'
fi
