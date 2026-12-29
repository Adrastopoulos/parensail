#!/bin/sh
# Builds an installation in an empty directory, and trains its caches with a
# trial chat. Fails if the chat does not work.
#
#   build.sh DIRECTORY LIBRARIES    for this machine, with its JDK and Clojure CLI
#   build.sh --portable DIRECTORY   complete, with a Java runtime and the libraries
set -eu

portable=
if [ "$1" = --portable ]; then portable=yes; shift; fi
source=$(cd "$(dirname "$0")/.." && pwd -P)
version=$(cd "$1" && pwd -P)
libraries=${2:-"$version/deps"}
trial=$(mktemp -d)
trap 'rm -rf -- "$trial"' EXIT
trap 'exit 1' HUP INT TERM

cd "$source"
# Bind the source commit to this build. An export has no commit, and must not
# report the commit of a repository around it.
checkout() { git --no-optional-locks --git-dir=.git --work-tree=. "$@" 2>/dev/null; }
if commit=$(checkout rev-parse --verify HEAD) &&
    changes=$(checkout status --porcelain --untracked-files=all -- deps.edn src bin install install.sh); then
    revision="\"$commit${changes:+-dirty}\""
else
    revision=nil
fi

number=nil
if [ -n "${PARENSAIL_VERSION:-}" ]; then number="\"$PARENSAIL_VERSION\""; fi

cp -R src "$version/"
if [ ! -f "$version/deps.edn" ]; then cp deps.edn "$version/"; fi
mkdir -p "$version/bin" "$version/classes/parensail" "$libraries"
install -m 755 bin/parensail "$version/bin/parensail"
printf '{:version %s :revision %s :built-at "%s"}\n' "$number" \
    "$revision" "$(date -u +%Y-%m-%dT%H:%M:%SZ)" > "$version/classes/parensail/build.edn"
# The person can need these files before the application can start.
mkdir "$version/platform"
cp -R src/parensail/platform/linux src/parensail/platform/macos "$version/platform/"

cli=$(dirname "$(dirname "$(realpath "$(command -v clojure)")")")
cd "$version"
printf '"-Duser.home=%s"\n' "$libraries" > clojure.jvm
CLJ_JVM_OPTS="${CLJ_JVM_OPTS:-} @clojure.jvm"
export CLJ_JVM_OPTS
if [ -n "$portable" ]; then
    # Names in the launch arguments are relative, so that the directory can move.
    set -- -J-Dparensail.portable=true
else
    # Clients can be launched by an editor without the shell PATH, so keep where Clojure is.
    set -- "-J-Dparensail.clojure=$cli"
fi
clojure -Srepro -J-XX:+UseSerialGC -J-XX:TieredStopAtLevel=1 -J-Dclojure.compile.path=classes "$@" \
    -M:compile "$source/install/build.clj"
jdk=$(cat .jdk)
rm -rf src classes clojure.jvm .jdk
if [ -n "$portable" ]; then
    rm -rf .cpcache deps.edn deps/.clojure deps/.gitlibs
    # The REPL is open to any code, so it gets all of Java SE. The others are for
    # sign-ins, ZIP files and libraries.
    "$jdk/bin/jlink" --add-modules java.se,jdk.httpserver,jdk.unsupported,jdk.zipfs \
        --strip-debug --no-header-files --no-man-pages --output runtime
    jdk=runtime
fi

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
    echo 'The new release failed its trial chat.' >&2
    exit 1
fi
rm trial.args
printf '%s\n' "$jdk" > .parensail-install
