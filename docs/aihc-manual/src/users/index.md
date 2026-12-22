# User guide

This part of the manual is for people who use the compiler.

| Page | Content |
| --- | --- |
| [Getting started](getting-started.md) | Get the compiler and build a first program. |
| [Command line](command-line.md) | The `aihc` commands and their options. |
| [Warnings](warnings.md) | The warnings of local packages and the `-W` options. |
| [Shared build cache](build-cache.md) | Share compiled units between build roots, worktrees, and machines. |
| [Foreign callbacks](callbacks.md) | Call Haskell functions from C. |
| [Profiling](profiling.md) | Find the functions that use the most time and memory. |
| [Ticky counters](ticky-counters.md) | Count how many times each function of a program runs. |
| [Program coverage](coverage.md) | Find the parts of a library that the tests do not use. |
| [Fuzz a program](fuzz.md) | Find inputs that make a program fail. |
| [Eventlog](eventlog.md) | Record the collections, threads, and markers of a run, and read them with the GHC tools. |
| [Libraries](libraries.md) | The released AIHC libraries that other projects can use. |

!!! note
    AIHC is under construction.
    Some programs that GHC accepts do not compile with AIHC.
    Report each problem as a [GitHub issue](https://github.com/ai-haskell-compiler/aihc/issues).
