#!/bin/sh
# Installs a complete release into an empty home, and uses it with nothing else
# installed. On Linux this changes the machine: it runs the command that prepares
# the sandbox. Meant for a machine that is thrown away.
#
#   new-person.sh                          the public line, from parensail.org
#   new-person.sh ADDRESS-OF-THE-RELEASE   this script, with a release from there
set -eu

script=$(cd "$(dirname "$0")/../.." && pwd -P)/site/install
home=$(mktemp -d)
mkdir "$home/a project"
person() { env -i HOME="$home" XDG_CONFIG_HOME="$home/.config" XDG_STATE_HOME="$home/.local/state" PATH=/usr/bin:/bin TERM=xterm-256color "$@"; }
want() { if [ "$1" != "$2" ]; then printf 'Expected %s, not %s.\n' "$1" "$2" >&2; exit 1; fi; }

if person sh -c 'command -v clojure'; then echo 'This machine still has Clojure.' >&2; exit 1; fi
if [ $# = 0 ]; then
    person sh -c 'curl -fsSL parensail.org/install | sh'
else
    person PARENSAIL_RELEASES="$1" sh < "$script"
fi
cd "$home/a project"
parensail=$home/.local/bin/parensail
person "$parensail" --version
person "$home/.local/bin/parensail-desktop" --help
# The display is optional. Check the installed client without opening a window.
app=$home/.local/share/parensail/app
(cd "$app" && person runtime/bin/java @desktop.args -e '(require (quote parensail.desktop.client)) (assert (clojure.java.io/resource "parensail/desktop.css")) (Class/forName "javafx.stage.Window" false (clojure.lang.RT/baseLoader))')

if ! person "$parensail" eval 1 > "$home/said" 2>&1; then
    # The first start on Linux says what the sandbox needs, in one command.
    cat "$home/said"
    grep -o 'sudo sh -c .*' "$home/said" > "$home/prepare.sh"
    sh -e "$home/prepare.sh" > "$home/log" 2>&1 || { cat "$home/log" >&2; exit 1; }
fi

want 42 "$(person "$parensail" eval '(+ 40 2)')"
want '"42"' "$(person "$parensail" eval '(spit "answer" "42") (slurp "answer")')"
if person "$parensail" eval '(slurp "https://example.org")' > /dev/null 2>&1; then echo 'The sandbox has a network.' >&2; exit 1; fi
# Without a model, a script is told what to do.
if echo hello | person "$parensail" > "$home/said" 2>&1; then exit 1; fi
cat "$home/said"
grep -q 'No model service is set' "$home/said"

python3 "$(dirname "$script")/../test/install/first_start.py" "$parensail" "$home"
rm -rf -- "$home"
