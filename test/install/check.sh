#!/bin/sh
# Checks that site/install never leaves a person with a broken Parensail. The
# releases here are small stand-ins.
set -eu

script=$(cd "$(dirname "$0")/../.." && pwd -P)/site/install
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
home="$work/a home"
mkdir "$home"

# release NAME LINE: a release whose program runs this shell line
release() {
    mkdir -p "$work/$1/parensail/bin"
    printf '#!/bin/sh\n%s\n' "$2" > "$work/$1/parensail/bin/parensail"
    chmod +x "$work/$1/parensail/bin/parensail"
    cp -p "$work/$1/parensail/bin/parensail" "$work/$1/parensail/bin/parensail-desktop"
    echo runtime > "$work/$1/parensail/.parensail-install"
    for platform in macos-arm64 linux-x64 linux-arm64; do
        tar -czf "$work/$1/parensail-$platform.tar.gz" -C "$work/$1" parensail
    done
    (cd "$work/$1" && { sha256sum ./*.tar.gz 2>/dev/null || shasum -a 256 ./*.tar.gz; } | sed 's|\./||' > SHA256SUMS)
}
install() { env -u XDG_DATA_HOME HOME="$home" PARENSAIL_RELEASES="file://$work/$1" sh < "$script"; }
expect() {
    actual=$("$home/.local/bin/parensail" --version)
    if [ "$actual" != "$1" ]; then echo "Expected $1 after $2, not $actual." >&2; exit 1; fi
    if [ "$("$home/.local/bin/parensail-desktop" --help)" != "$1" ]; then echo "The desktop did not follow $2." >&2; exit 1; fi
    if [ "$(ls "$home/.local/share/parensail/versions" | wc -l)" -ne "$3" ]; then echo "Files stay after $2." >&2; exit 1; fi
}
refuse() {
    if install "$1" > "$work/log" 2>&1; then echo "Installed $2." >&2; exit 1; fi
    expect one "$2" 1
}

release first 'echo one'
install first
expect one 'the first installation' 1

# The newest version is here, so only its link comes back. Without the archives, a
# second download would fail.
rm "$home/.local/bin/parensail" "$home/.local/bin/parensail-desktop" "$work"/first/*.tar.gz
install first
expect one 'an installation without its link' 1

# Another program with this name stays, as a file and as a link.
echo other > "$work/other"
for name in parensail parensail-desktop; do
    for put in cp 'ln -s'; do
        rm "$home/.local/bin/$name"
        $put "$work/other" "$home/.local/bin/$name"
        if install first > "$work/log" 2>&1; then echo 'Accepted another program as the command.' >&2; exit 1; fi
        if [ "$(cat "$home/.local/bin/$name")" != other ]; then echo 'Another program was replaced.' >&2; exit 1; fi
    done
    rm "$home/.local/bin/$name"
    install first
done

release changed 'echo changed'
for file in "$work"/changed/*.tar.gz; do printf x >> "$file"; done
refuse changed 'an archive with a wrong checksum'

release cut 'echo cut'
for file in "$work"/cut/*.tar.gz; do head -c 60 "$file" > "$work/part"; mv "$work/part" "$file"; done
(cd "$work/cut" && { sha256sum ./*.tar.gz 2>/dev/null || shasum -a 256 ./*.tar.gz; } | sed 's|\./||' > SHA256SUMS)
refuse cut 'an archive that is cut off'

release broken 'exit 1'
refuse broken 'a version that does not start'
refuse missing 'a release that does not exist'

# A connection can end within the script.
head -c "$(($(wc -c < "$script") - 6))" "$script" > "$work/half"
env -u XDG_DATA_HOME HOME="$home" PARENSAIL_RELEASES="file://$work/first" sh < "$work/half" || :
expect one 'half of the script' 1

release second 'echo two'
install second
# An open chat can still use the version before.
expect two 'an update' 2
echo 'The installer keeps a working version.'
