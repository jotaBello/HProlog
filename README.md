<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/banner-dark.svg">
    <source media="(prefers-color-scheme: light)" srcset="assets/banner-light.svg">
    <img alt="HProlog" src="assets/banner-light.svg" width="400">
  </picture>
</p>

<p align="center">
  <a href="CHANGELOG.md"><img alt="Version" src="https://img.shields.io/github/v/tag/jotaBello/HProlog?label=version&amp;style=flat-square&amp;color=453A62"></a>
  <a href="https://www.haskell.org/"><img alt="Haskell GHC2021" src="https://img.shields.io/badge/Haskell-GHC2021-5E5086?style=flat-square&amp;logo=haskell&amp;logoColor=white"></a>
  <a href="LICENSE"><img alt="MIT License" src="https://img.shields.io/badge/license-MIT-453A62?style=flat-square"></a>
</p>

HProlog is a minimalist logic programming interpreter written in Haskell for a Declarative Programming course.

It implements pure SLD resolution over definite (Horn) clauses, equation-based unification algorithms, lazy SLD derivation trees, and selectable depth-first (DFS) or breadth-first (BFS) search strategies—all wrapped in an interactive REPL.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/demo-dark.svg">
    <source media="(prefers-color-scheme: light)" srcset="assets/demo-light.svg">
    <img alt="HProlog REPL demo" src="assets/demo-light.svg" width="560">
  </picture>
</p>

## Features

- **Pure SLD Resolution**: Leftmost literal selection rule with step-indexed variable renaming.
- **Unification with Occurs Check**: Computes Most General Unifiers (`unify` / `unifyAll`) and rejects cyclic terms such as `X = f(X)`.
- **Lazy SLD Trees (DFS & BFS)**: Uses Haskell's lazy evaluation to construct potentially infinite SLD trees on demand, letting you switch between `DFS` (chronological backtracking) and `BFS` (complete search).
- **Prolog Syntax & List Sugar**: Supports facts, rules (`:-`), single-quoted atoms, numbers (as 0-arity atoms), anonymous variables (`_`), `%` line comments, and list notation (`[]`, `[a, b]`, `[H | T]`).
- **Interactive REPL**: Built with `haskeline`, featuring interactive answer stepping (`;` for more answers), live `:assert`, file loading/reloading, `:ast` inspection, standalone `:unify` equation solving, and `:tree` SLD derivation tree visualization.
- **Pure Scope**: By design, there are no cuts (`!`), arithmetic evaluation (`is`), or side-effect built-ins—only pure logic programming.

## Project Structure

```text
HProlog/
├── app/
│   ├── cli/
│   │   └── Main.hs      # Interactive REPL and CLI entry point
│   └── wasm/
│       ├── Bridge.hs    # Pure JSON bridge for WASM calls
│       └── Main.hs      # wasm32-wasi reactor exports
├── assets/              # Logo, README banners, and demo SVGs
├── examples/
│   ├── README.pl        # Sample facts used in the README demo
│   ├── cruzar_rio.pl    # Wolf, goat, and cabbage BFS planning example
│   ├── familia.pl       # Family relationships example
│   └── peano.pl         # Peano arithmetic example
├── site/
│   ├── index.html       # Landing page (/)
│   ├── styles.css
│   ├── main.js
│   └── playground/      # Browser WASM sandbox (/playground/)
├── src/
│   ├── Syntax.hs        # Core AST (Term, Clause, Program, Goal, Subst)
│   ├── Unify.hs         # Substitutions, occurs check, and MGU solver
│   ├── Solver.hs        # Variable renaming, SLD step resolution, answer extraction
│   ├── Search.hs        # Lazy SLDTree construction and DFS / BFS traversals
│   ├── Pretty.hs        # Prolog syntax pretty-printer
│   └── Parser.hs        # Tokenizer, recursive-descent parser
├── CHANGELOG.md         # Release history
├── hprolog.cabal        # Cabal package definition
└── LICENSE              # MIT License
```

## Getting Started

### Prerequisites

- GHC supporting `GHC2021` (`base >= 4.17 && < 5`)
- Cabal (`cabal-version: 3.0`)
- `haskeline` (automatically resolved by Cabal)

### Build & Run

```bash
# Build the executable
cabal build

# Start the interactive REPL
cabal run hprolog

# Start the REPL with one or more .pl files preloaded
cabal run hprolog -- path/to/file.pl
```

## REPL Usage

### Example Session

```text
HProlog — Prolog Interpreter.
Type ':help' for commands or enter a query directly.
 ?- :load examples/peano.pl
Loaded 'examples/peano.pl' (4 clauses).
 ?- add(s(z), s(s(z)), R).
  R = s(s(s(z))).;
false.
 ?- :bfs
Strategy switched to BFS (breadth-first search).
 ?- :strategy show
Search strategy will be shown in prompt (BFS).
[BFS] ?- peano(N).
  N = z.;
  N = s(z).;
  N = s(s(z)).
[BFS] ?- :tree 3 peano(N)
?- peano(N)
├── ✓ N = z.  {N = z}
└── peano(N_1)  {N = s(N_1)}
    ├── ✓ N = s(z).  {N_1 = z}
    └── peano(N_2)  {N_1 = s(N_2)}
        ├── ✓ N = s(s(z)).  {N_2 = z}
        └── peano(N_3)  …  {N_2 = s(N_3)}
[BFS] ?- :unify f(X) = f(a), Y = g(X)
  MGU: X = a, Y = g(a).
[BFS] ?- :unify X = f(X)
  false. (failed to unify / occurs check)
[BFS] ?- :ast [1, X]
  Prolog : [1, X]
  Haskell: Struct "." [Struct "1" [],Struct "." [Var "X",Struct "[]" []]]
```

Press `;` after an answer to request the next solution, or press `Enter` to stop.

### Prolog-Style Commands

| Command | Description |
| --- | --- |
| `<query>.` | Run a query (the trailing `.` is optional at the REPL prompt) |
| `[file].` / `[f1, f2].` | Load `.pl` file(s) into the KB (unquoted paths with `/` or `.` allowed; replaces if already loaded) |
| `consult(file).` | Load `file.pl` into the KB (unquoted paths with `/` or `.` allowed; replaces if already loaded) |
| `make.` | Reload all currently loaded `.pl` files from disk (preserving `:assert` clauses) |
| `listing.` | Print all clauses in the knowledge base |
| `halt.` | Exit the REPL |

### Meta-Commands

| Command | Alias | Description |
| --- | --- | --- |
| `:load <file.pl>` | `:l` | Load a `.pl` file (`.pl` extension optional; replaces clauses if already loaded) |
| `:reload` | `:r` | Reload all loaded `.pl` files (preserving `:assert` clauses) |
| `:assert <clause>.` | `:a` | Add a fact or rule live to the knowledge base |
| `:listing` | `:ls` | Print all clauses in the knowledge base |
| `:reset` | — | Clear the knowledge base and loaded file list |
| `:dfs` | — | Switch search strategy to Depth-First Search |
| `:bfs` | — | Switch search strategy to Breadth-First Search |
| `:strategy [show\|hide]` | — | Toggle or set whether `[DFS]` / `[BFS]` appears in the prompt |
| `:ast <term>` | — | Show both Prolog pretty output and the internal Haskell `Term` AST |
| `:unify <t1 = t2, ...>` | — | Solve unification equations directly with occurs check |
| `:tree [depth] <goal>` | `:t` | Show the SLD derivation tree (default depth 5) |
| `:clear` | — | Clear the terminal screen |
| `:help` | `:h` | Show the built-in command reference |
| `:quit` | `:q` | Exit the REPL |

## License

This project is licensed under the [MIT License](LICENSE).