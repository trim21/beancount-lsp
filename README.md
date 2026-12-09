# Beancount LSP

A language server for Beancount, installed the same way as Beancount itself: one package from PyPI.

Beancount is a Python package, so the natural place for its tooling is the same Python environment.
`beancount-lsp` is published on PyPI with prebuilt wheels, which means:

- **No binary to download and manage.** Adding it to your project is a single dependency line, next to `beancount` itself.
- **No Rust toolchain required.** Prebuilt wheels cover Linux (x86_64, aarch64), macOS (Intel, Apple Silicon), and Windows (x64, arm64).
- **Diagnostics match your Beancount version.** The server runs in the same interpreter as your `beancount` install and calls its loader, so what it reports is exactly what `bean-check` reports for your ledger.
- **Native speed.** The server itself is written in Rust, shipped as a PyO3 extension, so parsing and indexing stay fast on large journals.

## Install

Declare it alongside `beancount` in your `pyproject.toml`:

```toml
[project]
dependencies = [
  "beancount>=3,<4",
  "beancount-lsp",
]
```

Then sync the environment:

```bash
uv sync
# or: pip install -e .
```

Using `uv` without an existing project file? `uv add beancount-lsp` writes the same entry and installs it.
The package requires Python 3.10+ and installs two console scripts: `beancount-lsp` (preferred) and `beancount-langauge-server` (compat alias).

## Quick start

1. Pick your main journal file (the one that includes the rest). Call it `/path/to/main.bean`.
2. Configure your LSP client to start the server over stdio:
   - Command: `beancount-lsp`
   - Initialization options (required):
     ```json
     {
       "root_file": "/path/to/main.bean"
     }
     ```
3. Open any included Beancount file. The server parses the whole include graph from `root_file`, so features work across the entire journal, not just the file in front of you.

### VS Code

Install the Marketplace extension: [Beancount LSP](https://marketplace.visualstudio.com/items?itemName=trim21.beancount-lsp).
It looks for `beancount-lsp` in the workspace `.venv` first, then on `PATH`, so a project-local install as above is picked up automatically.
See [vscode/README.md](vscode/README.md) for settings, commands, and troubleshooting.

## Features

- **Diagnostics** from the Beancount loader, run against `root_file` and everything it includes, published per file with line/column data. Both push and pull (LSP 3.17) diagnostics are supported.
- **Completion** for account names (from every `open` directive in the graph), currencies, tags, links, and directive keywords, with fuzzy ranking.
- **Hover** for account notes (`note ACCOUNT "..."`) and for amounts, including inferred amounts on missing and expression postings.
- **Go to definition** from an account to its `open` directive, searching across included files.
- **Semantic tokens** for Beancount syntax, backed by tree-sitter.
- **Include expansion** of `include` directives and glob patterns, loaded transitively from `root_file`.

## Logging and troubleshooting

- Increase verbosity: `beancount-lsp --log-level debug`
- Write logs to a file: `beancount-lsp --log-file beancount-lsp.log`
- If the server exits immediately, verify that `root_file` exists and that `beancount` is importable in the same environment as `beancount-lsp`.
- The server uses full-document sync; incremental sync is not supported.

## Updating

Bump the dependency in `pyproject.toml` and re-sync. With `uv`, `uv lock --upgrade-package beancount-lsp` refreshes just this package.
