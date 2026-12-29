#!/bin/sh
# Each installation gets a directory of its own, and the link `app` names the
# current one. Running chats keep theirs. A new one counts only after it has
# worked through a trial chat, so a failure leaves everything as it was.
set -eu

cd "$(dirname "$0")"
source=$(pwd -P)
root=${XDG_DATA_HOME:-"$HOME/.local/share"}/parensail
bin=$HOME/.local/bin
app=$root/app
link=$bin/parensail

case $(uname -s) in
    Darwin) platform=macos ;;
    Linux) platform=linux ;;
    *) echo 'Parensail runs on macOS and Linux.' >&2; exit 1 ;;
esac
sh "resources/parensail/platform/$platform/check.sh"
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
if { [ -e "$app" ] || [ -L "$app" ]; } && [ ! -f "$app/.parensail-install" ]; then
    echo "Refusing to replace $app" >&2
    exit 1
fi

# The sandbox mounts only this store of libraries, apart from Maven settings and
# the user's other caches.
mkdir -p "$root/deps" "$root/versions" "$bin"
# HotSpot accepts a cache only for the exact paths of its training, so build in
# the final place.
version=$(mktemp -d "$(cd "$root/versions" && pwd -P)/$(date -u +%Y%m%dT%H%M%SZ).XXXXXX")
trial=$(mktemp -d)
finish() {
    if [ ! "$version" -ef "$app" ]; then rm -rf -- "$version"; fi
    rm -rf -- "$trial"
}
trap finish EXIT
trap 'exit 1' HUP INT TERM

# Bind the source commit to this build. An export has no commit, and must not
# report the commit of a repository around it.
checkout() { git --no-optional-locks --git-dir=.git --work-tree=. "$@" 2>/dev/null; }
if commit=$(checkout rev-parse --verify HEAD) &&
    changes=$(checkout status --porcelain --untracked-files=all -- deps.edn src resources bin install install.sh); then
    revision="\"$commit${changes:+-dirty}\""
else
    revision=nil
fi

cp -R src resources "$version/"
if [ -d "$app/.cpcache" ] && cmp -s deps.edn "$app/deps.edn"; then
    # The same libraries need no new search. Keep the times, which show that.
    cp -Rp "$app/deps.edn" "$app/.cpcache" "$version/"
    resolved=yes
else
    cp deps.edn "$version/"
    resolved=
fi
mkdir "$version/bin" "$version/classes"
install -m 755 bin/parensail "$version/bin/parensail"
printf '{:revision %s :built-at "%s"}\n' "$revision" "$(date -u +%Y-%m-%dT%H:%M:%SZ)" \
    > "$version/resources/parensail/build.edn"

# Installed clients may be launched by an editor without the shell PATH, so
# keep where Clojure is.
cli=$(dirname "$(dirname "$(realpath "$(command -v clojure)")")")
cd "$version"
printf '"-Duser.home=%s"\n' "$root/deps" > clojure.jvm
CLJ_JVM_OPTS="${CLJ_JVM_OPTS:-} @clojure.jvm"
export CLJ_JVM_OPTS
if [ -z "$resolved" ]; then clojure -Srepro -P -M:test; fi
clojure -Srepro -J-XX:+UseSerialGC -J-XX:TieredStopAtLevel=1 -J-Dclojure.compile.path=classes \
    "-J-Dparensail.clojure=$cli" -M:compile "$source/install/build.clj"
rm -rf src resources classes clojure.jvm

jdk=$(cat .jdk)
run_trial() {
    env -u PARENSAIL_CONFIG "XDG_STATE_HOME=$trial/state" "$jdk/bin/java" -XX:AOTCacheOutput=client.aot @trial.args \
        "$source/install/trial.clj" "$version" "$trial" || return 1
    for process in $(cat "$trial/processes"); do
        tries=600
        while kill -0 "$process" 2>/dev/null && [ "$tries" -gt 0 ]; do
            sleep 0.1
            tries=$((tries - 1))
        done
    done
    ls client.aot worker.aot image.aot
}
if ! run_trial > "$trial/log" 2>&1; then
    cat "$trial/log" >&2
    echo 'Parensail was not installed, because the new release failed its trial chat.' >&2
    exit 1
fi
rm trial.args
mv .jdk .parensail-install

# An installation by an earlier installer is a directory, not a link.
if [ ! -L "$app" ] && [ -d "$app" ]; then mv "$app" "$version.replaced"; fi
ln -s "versions/$(basename "$version")" "$version.link"
# Neither system has the option of the other for "replace the link itself".
mv -fh "$version.link" "$app" 2>/dev/null || mv -fT "$version.link" "$app"
rm -rf -- "$version.replaced"
if [ ! -L "$link" ]; then ln -s "$app/bin/parensail" "$link"; fi
printf 'Installed %s\n' "$link"
