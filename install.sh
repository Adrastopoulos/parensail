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
# Bind the source commit to this build. An export has no commit, and must not
# report the commit of a repository around it.
checkout() { git --no-optional-locks --git-dir=.git --work-tree=. "$@" 2>/dev/null; }
if commit=$(checkout rev-parse --verify HEAD) &&
    changes=$(checkout status --porcelain --untracked-files=all -- deps.edn src resources bin install.sh); then
    revision="\"$commit${changes:+-dirty}\""
else
    revision=nil
fi
printf '{:revision %s :built-at "%s"}\n' "$revision" "$(date -u +%Y-%m-%dT%H:%M:%SZ)" \
    > "$stage/app/resources/parensail/build.edn"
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
    clojure -Srepro -J-Dclojure.compile.path=classes -M:compile -e \
        '(doseq [ns (quote [parensail.main parensail.image.main parensail.repl.worker parensail.acp])] (compile ns))
         (spit ".parensail-install" (System/getProperty "java.home"))
         ;; Package the sources as data. As .clj files in the JAR they could load
         ;; in place of the compiled classes.
         (require (quote parensail.introspection))
         (spit "resources/parensail/sources.edn" (pr-str (parensail.introspection/snapshot "src")))'
    jdk=$(cat .parensail-install)
    "$jdk/bin/jar" --create --file parensail.jar -C classes . -C resources .
    mv classes src resources "$stage/"
    # Installed clients may be launched by an editor without the shell PATH.
    # Resolve once. Quote each Java argument, including classpaths with spaces.
    cli=$(dirname "$(dirname "$(realpath "$(command -v clojure)")")")
    clojure -Srepro "-J-Dparensail.clojure=$cli" -M:installed -e '
        (require (quote clojure.edn) (quote clojure.string))
        (let [run (get-in (clojure.edn/read-string (slurp "deps.edn")) [:aliases :run])
              cp (System/getProperty "java.class.path")
              args (concat (:jvm-opts run)
                           [(str "-Dparensail.clojure=" (System/getProperty "parensail.clojure"))
                            "-Dparensail.deps=../deps" "-cp" cp "clojure.main"] (:main-opts run))]
          (spit "launch.args" (clojure.string/join "\n" (map pr-str args)))
          (spit "../classpath" cp))'
    cp=$(cat ../classpath)
    # AOT caches require a jar-only classpath and identical module permissions.
    # Train without opening any project, session or configured endpoint. The
    # worker has its own cache so it never needs the terminal's native access.
    if "$jdk/bin/java" -XX:+PrintFlagsFinal -version 2>&1 | grep -q ' AOTCacheOutput '; then
        "$jdk/bin/java" --enable-native-access=ALL-UNNAMED -XX:AOTCacheOutput=client.aot \
            -cp "$cp" clojure.main -e '(require (quote parensail.main) (quote parensail.acp))
            (.close (:client (parensail.provider/connect {:protocol :openai-chat :base-url "http://127.0.0.1"})))' >/dev/null
        "$jdk/bin/java" -Xmx256m -XX:-UsePerfData -XX:+DisableAttachMechanism -XX:AOTCacheOutput=worker.aot \
            -cp "$cp" clojure.main -e '(require (quote parensail.repl.worker))' >/dev/null
        "$jdk/bin/java" -Xmx256m -XX:-UsePerfData -XX:+DisableAttachMechanism -XX:AOTCacheOutput=image.aot \
            -cp "$cp" clojure.main -e '(require (quote parensail.image.main))' >/dev/null
    fi
    "$jdk/bin/java" @launch.args --help >/dev/null
)
if [ -d "$app" ]; then mv "$app" "$stage/old"; fi
if ! mv "$stage/app" "$app"; then
    if [ -d "$stage/old" ]; then mv "$stage/old" "$app"; fi
    exit 1
fi
if [ ! -L "$link" ]; then ln -s "$app/bin/parensail" "$link"; fi
printf 'Installed %s\n' "$link"
