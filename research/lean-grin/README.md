# Lean proofs about the GRIN simplifier

This directory has a research study. Its question is:

> Can AIHC translate one of its own optimizations to Lean 4, and can we prove
> that the translated code is correct?

The answer is yes, for a part of the simplifier. `FINDINGS.md` has the results,
the limits, and the recommendation.

- The compiler stays in Haskell.
- A translator uses the front end of AIHC. It reads `Aihc.Grin.Simplify` and
  writes Lean code. No person changes that code.
- The translator also reads the list functions of `aihc-base` that the
  simplifier uses.
- The proofs are about the generated function `simplifyExpr`, and not about a
  copy that a person wrote.

A second translator, `aihc-fc-lean`, reads the System FC of the whole program. It
translates the simplifier with the code of `containers`, `text`, and `base`. It
has tests, but no proofs. "Experiment 9" of `FINDINGS.md` has the results.

This is not a part of the compiler, and CI does not run it.

## Directories

| Directory | Contents | Origin |
| --- | --- | --- |
| `source/` | The optimization (`OPTIMIZATION.md`), the translator, and the package that selects the GRIN modules | By hand |
| `generated/` | The Lean code of the GRIN syntax, the free variables, the simplifier, and the library functions | `aihc-lean`, not in the repository |
| `source/program/` | The program that reaches the simplifier, and `lean-settings.txt` with the functions to translate | By hand |
| `source/fc-translator/` | The translator from System FC | By hand |
| `whole/` | The Lean code of the simplifier and of all its library code | `aihc-fc-lean`, not in the repository |
| `runtime/Primop.lean`, `runtime/External/` | The primitive operations, `memcmp`, `listArray`, and `accumArray` for `whole/` | By hand, trusted |
| `runtime/Primop/Recursion.lean` | The rules for recursive functions | By hand, checked by Lean |
| `runtime/Hs.lean` | Maps, sets, and text | By hand, trusted |
| `runtime/Hs/` | Termination rules, and the code of `stronglyConnComp` for the tests | By hand, not trusted by the proofs |
| `model/` | The GRIN machine | By hand, trusted |
| `proofs/` | The theorems and their explanation | By hand, checked by Lean |
| `tests/` | Examples, the comparison with Haskell, and the axiom check | By hand |
| `tests/Compare/` | `Fixtures.lean`, `Random.lean`, and `Runs.lean` have the test data | `aihc-lean-compare`, not in the repository |
| `tests/Whole/` | `Fixtures.lean` and `Random.lean` have the same test data for `whole/` | `aihc-lean-compare`, not in the repository |
| `scripts/` | The commands below | By hand |

Start with `source/OPTIMIZATION.md`, `model/README.md`, and `proofs/README.md`.
The last theorem of `proofs/Grin/WholeProgram.lean` is the main result.

## Commands

You need `nix`. Do all steps:

```bash
research/lean-grin/scripts/check.sh
```

The script has four steps, and you can also run each step:

| Script | Work | Time |
| --- | --- | --- |
| `regenerate.sh` | Translate the Haskell code to `generated/` | 1.5 minutes |
| `whole.sh` | Translate the whole program to `whole/` | 25 seconds |
| `compare.sh` | Run the Haskell simplifier and the Haskell interpreter, and write the test data | 10 seconds |
| `lean.sh` | Check the proofs and the tests | 1 minute |

The first run of `regenerate.sh` builds the compiler library. This takes about
15 minutes. `lean.sh` also prints how many functions of the fixtures the theorem
includes. The first run gets Lean from the nixpkgs that `flake.lock` pins.

After a change of the simplifier, run `check.sh` again.

## The generated files

The repository does not have the generated files. Git ignores them, for these
reasons:

- They become old with each change of the simplifier, and CI does not find this.
- Each run of `check.sh` writes them again. Thus the proofs are always about the
  present Haskell code.
- The test data is more than 1 MB.

This is an example of the output. The Haskell code is:

```haskell
isEvaluated :: Env -> GrinValue -> Bool
isEvaluated env value =
  case knownNode env value of
    Just node -> isValueNode node
    Nothing ->
      case value of
        GrinVarValue var -> Set.member var (envEvaluated env)
        _ -> False
```

The translator writes this Lean code:

```lean
/-- `Aihc.Grin.Simplify.isEvaluated` -/
def isEvaluated (env : Env) (value : GrinValue) : Bool :=
  match knownNode env value with
  | .some node => isValueNode node
  | .none =>
    match value with
    | .GrinVarValue var => Hs.Set.member var env.envEvaluated
    | _ => false
```

## Limits

- The main theorem includes binds, `case`, stores, evaluations, and direct
  calls. It does not include inlined functions, `apply`, or box workers. It
  includes 41 of the 86 function bodies in the fixtures.
- The translator, `runtime/Hs.lean`, and the model are trusted.
- The comparison with Haskell is a test, and not a proof.
- The proofs are about `generated/`. No proof is about `whole/`.
