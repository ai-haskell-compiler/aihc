# Developer manual

This part of the manual is for people who change the compiler.
It describes the design of the compiler and of its run-time system.

| Page | Content |
| --- | --- |
| [Compiler pipeline](pipeline/index.md) | The components of the compiler and their boundaries. |
| [Optimization profiles](optimization-profiles.md) | The optimizations of `-O0`, `-O1`, `-O2`, and `-Os`, and the rules for a pass in `-O0`. |
| [Info tables](info-tables.md) | How the run-time system describes each object in managed memory. |
| [Era heap census design](heap-eras.md) | The design of the era word of each heap object and of the census of `-he`. |
| [Info table provenance design](info-table-provenance.md) | The design of a table that gives the source of each info table, and the stages of the work. |
| [Optimization remarks design](optimization-remarks.md) | The design of structured records of the decisions of the optimizer, and the stages of the work. |
| [Template Haskell design](template-haskell.md) | The plan to run splices in a WebAssembly sandbox. |
| [Documentation comments design](documentation.md) | How the compiler collects and stores Haddock documentation comments for `:doc` and `getDoc`. |
| [Weak pointers and finalizers design](weak-pointers.md) | The plan to give weak pointers, finalizers, and GC requests the semantics of GHC. |

## Development workflow

The repository uses `just` as its command runner.

| Command | Purpose |
| --- | --- |
| `just fmt` | Format all Nix, Cabal, and C files. |
| `just test` | Run all tests and hide successful results. |
| `just check` | Run the format check and the fast tests. CI also runs the slow tests. |
| `just docs` | Serve this manual at `http://127.0.0.1:8000/`. |
| `just docs-examples` | Compile the [pipeline examples](pipeline/examples.md) of this manual with `aihc-dev pipeline-examples`. `just docs` does this first. |

Run `just fmt` and `just check` before each commit.
The file [AGENTS.md](https://github.com/ai-haskell-compiler/aihc/blob/main/AGENTS.md) gives the full development rules.

## Design documents

The directory [docs/](https://github.com/ai-haskell-compiler/aihc/tree/main/docs) of the repository has the design documents of each compiler stage.
This manual will absorb them over time.
