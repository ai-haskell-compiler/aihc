# Lean proofs about the GRIN simplifier

This directory has a research study. Its question is:

> Can AIHC translate one of its own optimizations to Lean 4, and can we prove
> that the translated code is correct?

The answer is yes, for a part of the simplifier. `FINDINGS.md` has the results,
the limits, and the recommendation.

- The compiler stays in Haskell.
- A translator uses the front end of AIHC. It reads `Aihc.Grin.Simplify` and
  writes Lean code. No person changes that code.
- The proofs are about the generated function `simplifyExpr`, and not about a
  copy that a person wrote.

This is not a part of the compiler, and CI does not run it.

## Directories

| Directory | Contents | Origin |
| --- | --- | --- |
| `source/` | The optimization (`OPTIMIZATION.md`), the translator, and the package that selects the GRIN modules | By hand |
| `generated/` | The Lean code of the GRIN syntax, the free variables, and the simplifier | `aihc-lean` |
| `runtime/` | The Haskell library functions in Lean | By hand, trusted |
| `model/` | The GRIN machine | By hand, trusted |
| `proofs/` | The theorems and their explanation | By hand, checked by Lean |
| `tests/` | Examples, the comparison with Haskell, and the axiom check | By hand. `aihc-lean-compare` writes `Compare/Fixtures.lean`, `Compare/Random.lean`, and `Compare/Runs.lean`. |
| `scripts/` | The commands below | By hand |

Start with `source/OPTIMIZATION.md`, `model/README.md`, and `proofs/README.md`.
The last theorem of `proofs/Grin/WholeProgram.lean` is the main result.

## Commands

You need `nix`. Check the proofs and the tests:

```bash
research/lean-grin/scripts/lean.sh
```

This takes about one minute. It also prints how many functions of the fixtures the
theorem includes. The first run also gets Lean from the nixpkgs that
`flake.lock` pins.

Write the generated code again after a change of the simplifier:

```bash
research/lean-grin/scripts/regenerate.sh
```

Run the Haskell simplifier and the Haskell interpreter again to get new test
data:

```bash
research/lean-grin/scripts/compare.sh
```

Do all steps, and fail when a generated file is not up to date:

```bash
research/lean-grin/scripts/check.sh
```

The first translation builds the compiler library. This takes about 15 minutes.
After that, a translation takes about 1.5 minutes.

## Limits

- The main theorem includes binds, `case`, stores, evaluations, and direct
  calls. It does not include inlined functions, `apply`, or box workers. It
  includes 41 of the 86 function bodies in the fixtures.
- The translator, `runtime/Hs.lean`, and the model are trusted.
- The comparison with Haskell is a test, and not a proof.
