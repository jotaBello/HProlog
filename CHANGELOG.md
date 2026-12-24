# Changelog

All notable changes to `hprolog` are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to the Haskell [Package Versioning Policy](https://pvp.haskell.org/).

## 1.0.0.0 — 2026-12-24

- Added `:tree [depth] <goal>` (alias `:t`) SLD derivation tree visualizer with Unicode connectors, status markers (`✓`, `✗`, `…`), and per-step substitutions (`SLDTree` / `buildTree` in `Search`, `prettyTree` in `Pretty`).
- Added `examples/cruzar_rio.pl` (wolf, goat, and cabbage BFS planning example).
- Removed `examples/*.pl` from Cabal `extra-source-files` (kept in the repository).
- Updated `README.md` to document `:tree` / `:t` and `examples/cruzar_rio.pl`.

## 0.9.5.0 — 2026-12-23

- First Hackage-ready release of HProlog (executable pure Haskell Prolog interpreter and interactive REPL).
- Packaged `hprolog` as an executable-only package (internal modules kept flat in `src/`).
- Completed Cabal package metadata (`author`, `maintainer` email, `homepage`, `bug-reports`, `CHANGELOG.md`, `assets/*.svg`, and `examples/*.pl`).
- Added MIT License (`LICENSE`).
- Pure SLD resolution with leftmost literal selection, step-indexed variable renaming, unification with occurs check, lazy SLD trees with DFS/BFS search (two-list FIFO queue for BFS), and `haskeline`-powered REPL with `:load`, `:reload`, `:assert`, `:listing`, `:reset`, `:dfs`, `:bfs`, `:strategy`, `:ast`, and `:unify`.
