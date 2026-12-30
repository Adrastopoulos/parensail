#!/bin/sh
# Each installation gets a directory of its own, and the link `app` names the
# current one. Running chats keep theirs. A new one counts only after it has
# worked through a trial chat, so a failure leaves everything as it was.
set -eu

cd "$(dirname "$0")"
root=${XDG_DATA_HOME:-"$HOME/.local/share"}/parensail
bin=$HOME/.local/bin
app=$root/app

case $(uname -s) in
    Darwin) platform=macos ;;
    Linux) platform=linux ;;
    *) echo 'Parensail runs on macOS and Linux.' >&2; exit 1 ;;
esac
sh "src/parensail/platform/$platform/check.sh"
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
for name in parensail parensail-desktop; do
    if { [ -e "$bin/$name" ] || [ -L "$bin/$name" ]; } && [ "$(readlink "$bin/$name" || :)" != "$app/bin/$name" ]; then
        echo "Refusing to replace $bin/$name" >&2
        exit 1
    fi
done
if { [ -e "$app" ] || [ -L "$app" ]; } && [ ! -f "$app/.parensail-install" ]; then
    echo "Refusing to replace $app" >&2
    exit 1
fi

# The sandbox mounts only this store of libraries, apart from Maven settings and
# the user's other caches.
mkdir -p "$root/deps" "$root/versions" "$bin"
version=$(mktemp -d "$(cd "$root/versions" && pwd -P)/$(date -u +%Y%m%dT%H%M%SZ).XXXXXX")
trap 'if [ ! "$version" -ef "$app" ]; then rm -rf -- "$version"; fi' EXIT
trap 'exit 1' HUP INT TERM

if [ -d "$app/.cpcache" ] && cmp -s deps.edn "$app/deps.edn"; then
    # The same libraries need no new search. Keep the times, which show that.
    cp -Rp "$app/deps.edn" "$app/.cpcache" "$version/"
else
    # Project checks also need the test runner.
    printf '"-Duser.home=%s"\n' "$root/deps" > "$version/clojure.jvm"
    CLJ_JVM_OPTS="${CLJ_JVM_OPTS:-} @$version/clojure.jvm" clojure -Srepro -P -M:test
fi
if ! bin/build "$version" "$root/deps"; then
    echo 'Parensail was not installed.' >&2
    exit 1
fi

# An installation by an earlier installer is a directory, not a link.
if [ ! -L "$app" ] && [ -d "$app" ]; then mv "$app" "$version.replaced"; fi
ln -s "versions/$(basename "$version")" "$version.link"
# Neither system has the option of the other for "replace the link itself".
mv -fh "$version.link" "$app" 2>/dev/null || mv -fT "$version.link" "$app"
rm -rf -- "$version.replaced"
for name in parensail parensail-desktop; do
    if [ ! -L "$bin/$name" ]; then ln -s "$app/bin/$name" "$bin/$name"; fi
    printf 'Installed %s\n' "$bin/$name"
done
