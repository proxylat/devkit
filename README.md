# devkit

[![CI](https://github.com/proxylat/devkit/actions/workflows/ci.yml/badge.svg)](https://github.com/proxylat/devkit/actions/workflows/ci.yml)

Declarative machine manifest, package inventory, and TUI installer for Linux and Windows.

## Why

Setting up a new machine or auditing what is installed across `winget`, `npm`, `pipx`, `uv`, `cargo`, `pacman`, `apt`, and `curl:` scripts usually means juggling ad-hoc scripts. `devkit` keeps one TOML manifest (`snap.toml`) as the source of truth.

## Install

### GitHub Releases

Download the latest `devkit` binary (Linux) or `devkit.exe` (Windows) from [GitHub Releases](https://github.com/proxylat/devkit/releases).

### From Source

```bash
eval $(opam env --switch=system)
opam install . --deps-only --with-test -y
dune build --profile release bin/main.exe
```

## Quickstart

```bash
# Scan installed packages and write snap.toml
devkit export snap.toml

# Preview or apply the manifest in the TUI
devkit
```

## Manifest & Commands

- `devkit` — launch the interactive TUI
- `devkit export <file>` — export installed packages (`--only`, `--except`)
- `devkit show` — print resolved manifest items
- `devkit doctor` — cross-check environment and package managers

Supported sources: `winget`, `npm`, `pipx`, `uv`, `cargo`, `pacman`, `apt`, `curl:`, `gitlab`, `forgejo`, `registry`.

## Requirements

- OCaml 5.5.0 + `dune` (for building from source)
- Any supported package managers you want scanned or installed

## Limitations

- `curl:` rows execute remote install scripts; review your manifest before applying.

## Development

```bash
eval $(opam env --switch=system)
dune runtest
dune build @fmt
```

## License

MIT
