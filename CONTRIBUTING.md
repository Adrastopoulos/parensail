# Contributing to Trimarun

Trimarun is an MIT-licensed, standalone Rust workspace. Contributions, bug reports, plugins, and Scheme recipes are welcome.

## Development Setup

```bash
git clone https://github.com/gabeql/trimarun.git
cd trimarun
cargo build --workspace
```

On Ubuntu / Debian Linux, install the graphics headers before building `trimarun-desktop`:

```bash
sudo apt-get install -y pkg-config libssl-dev libxcb1-dev libxcb-render0-dev \
  libxcb-shape0-dev libxcb-xfixes0-dev libxkbcommon-dev libxkbcommon-x11-dev \
  libwayland-dev libvulkan-dev libfontconfig1-dev
```

## Verification Before Opening a PR

```bash
cargo fmt --all -- --check
cargo clippy --workspace --all-targets -- -D warnings
cargo test --workspace
```

## Code Organization Guidelines

- Keep modules focused and single-responsibility (target 80–300 lines per Rust file).
- Preserve native coding-agent tool loops rather than replacing them with bespoke prompt wrappers.
- Keep `trimarun-protocol` free of I/O and runtime dependencies.
- Keep workspace file operations strictly confined to each thread's workspace root.
