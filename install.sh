#!/bin/sh
set -eu

cd "$(dirname "$0")"
root=${XDG_DATA_HOME:-"$HOME/.local/share"}/parensail
bin=${HOME}/.local/bin
app=$root/app
link=$bin/parensail

if [ "$(uname -s)" != Darwin ] || [ ! -x /usr/bin/sandbox-exec ]; then
    echo 'Parensail requires macOS with sandbox-exec.' >&2
    exit 1
fi
if [ -x "$root/clojure/bin/clojure" ]; then
    PATH=$root/clojure/bin:$PATH
    export PATH
fi
if ! java -version 2>&1 | awk -F'"' '/version/ {ok=($2+0 >= 25); exit} END {exit !ok}'; then
    echo 'Parensail requires JDK 25 or newer.' >&2
    exit 1
fi
if ! command -v clojure >/dev/null 2>&1; then
    echo 'Install the Clojure CLI first: https://clojure.org/guides/install_clojure' >&2
    exit 1
fi
if { [ -e "$link" ] || [ -L "$link" ]; } && [ "$(readlink "$link" || :)" != "$app/bin/parensail" ]; then
    echo "Refusing to replace $link" >&2
    exit 1
fi
if [ -L "$app" ] || { [ -e "$app" ] && [ ! -f "$app/.parensail-install" ]; }; then
    echo "Refusing to replace $app" >&2
    exit 1
fi

mkdir -p "$root" "$bin"
stage=$(mktemp -d "$root/install.XXXXXX")
trap 'rm -rf -- "$stage"' EXIT
mkdir -p "$stage/app/bin"
cp -R deps.edn src resources "$stage/app/"
install -m 755 bin/parensail "$stage/app/bin/parensail"
# Keep the libraries needed by project checks separate from Maven settings and
# the user's other dependency caches. The sandbox mounts only this store.
mkdir -p "$root/deps"
printf '"-Duser.home=%s"\n' "$root/deps" > "$stage/clojure.jvm"
(
    cd "$stage/app"
    export CLJ_JVM_OPTS="${CLJ_JVM_OPTS:-} @../clojure.jvm"
    mkdir classes
    clojure -Srepro -P -M:test
    clojure -Srepro -P -M:installed:run
    clojure -Srepro -J-Dclojure.compile.path=classes -M:installed -e \
        '(doseq [ns (quote [parensail.main parensail.repl.worker parensail.acp])] (compile ns))'
    clojure -Srepro -M:installed:run --help >/dev/null
)
touch "$stage/app/.parensail-install"
if [ -d "$app" ]; then mv "$app" "$stage/old"; fi
if ! mv "$stage/app" "$app"; then
    if [ -d "$stage/old" ]; then mv "$stage/old" "$app"; fi
    exit 1
fi
if [ ! -L "$link" ]; then ln -s "$app/bin/parensail" "$link"; fi
printf 'Installed %s\n' "$link"
