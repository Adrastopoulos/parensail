#!/bin/sh
set -eu

# Trimarun installer — https://trima.run
# Downloads verified release binaries when available, or builds from source via Cargo.

REPO="gabeql/trimarun"
INSTALL_DIR="${TRIMARUN_INSTALL_DIR:-$HOME/.local/bin}"

say() {
  printf '%s\n' "$*"
}

need_cmd() {
  command -v "$1" >/dev/null 2>&1 || {
    say "error: required command '$1' not found" >&2
    exit 1
  }
}

sha256_file() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | awk '{print $1}'
  elif command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$1" | awk '{print $1}'
  else
    say "error: neither sha256sum nor shasum found" >&2
    exit 1
  fi
}

detect_target() {
  os="$(uname -s)"
  arch="$(uname -m)"
  case "$os" in
    Darwin) os_tag="apple-darwin" ;;
    Linux)  os_tag="unknown-linux-gnu" ;;
    *)
      say "error: unsupported OS '$os'" >&2
      exit 1
      ;;
  esac
  case "$arch" in
    arm64|aarch64) arch_tag="aarch64" ;;
    x86_64|amd64)  arch_tag="x86_64" ;;
    *)
      say "error: unsupported architecture '$arch'" >&2
      exit 1
      ;;
  esac
  printf '%s-%s' "$arch_tag" "$os_tag"
}

install_from_release() {
  target="$1"
  need_cmd curl
  need_cmd tar

  api_url="https://api.github.com/repos/$REPO/releases/latest"
  tag="$(curl -fsSL "$api_url" 2>/dev/null | sed -n 's/.*"tag_name"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/p' | head -n 1 || true)"
  [ -n "$tag" ] || return 1

  asset="trimarun-${tag}-${target}.tar.gz"
  base="https://github.com/$REPO/releases/download/$tag"
  tmpdir="$(mktemp -d)"
  trap 'rm -rf "$tmpdir"' EXIT

  say "Downloading Trimarun $tag ($target)..."
  curl -fsSL "$base/$asset" -o "$tmpdir/$asset" || return 1
  curl -fsSL "$base/SHA256SUMS" -o "$tmpdir/SHA256SUMS" || return 1

  expected="$(awk -v f="$asset" '$2 == f || $2 == "*" f {print $1}' "$tmpdir/SHA256SUMS" | head -n 1)"
  [ -n "$expected" ] || {
    say "error: checksum entry missing for $asset" >&2
    return 1
  }
  actual="$(sha256_file "$tmpdir/$asset")"
  if [ "$expected" != "$actual" ]; then
    say "error: SHA-256 mismatch for $asset (expected $expected, got $actual)" >&2
    exit 1
  fi

  mkdir -p "$INSTALL_DIR"
  tar -xzf "$tmpdir/$asset" -C "$tmpdir"
  for bin in trimarun trimarund trimarun-desktop; do
    if [ -f "$tmpdir/$bin" ]; then
      install -m 755 "$tmpdir/$bin" "$INSTALL_DIR/$bin"
    fi
  done
  say "Installed verified Trimarun $tag into $INSTALL_DIR"
  return 0
}

install_from_cargo() {
  need_cmd cargo
  say "No prebuilt release archive found for this platform; installing from source via cargo..."
  cargo install --git "https://github.com/$REPO" trimarun-daemon trimarun-cli trimarun-desktop
}

main() {
  target="$(detect_target)"
  if ! install_from_release "$target"; then
    install_from_cargo
  fi
  say ""
  say "Done. Run 'trimarun' to open the desktop app, 'trimarun tui' for the terminal workbench, or 'trimarun pair' for mobile."
}

main "$@"
