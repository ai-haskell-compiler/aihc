# Lean proofs about the GRIN simplifier

This directory has a research study. Its question is:

> Can AIHC translate one of its own optimizations to Lean 4, and can we prove
> that the translated code is correct?

The answer is yes, for a part of the simplifier. `FINDINGS.md` has the results,
the limits, and the recommendation.

- The compiler stays in Haskell.
- The translator `aihc-fc-lean` reads the System FC of a whole program and writes
  Lean code. No person changes that code.
- The translation has the simplifier, and the code of `containers`, `text`, and
  `base` that the simplifier uses.
- The proofs are about the generated function `simplifyExpr`, and not about a
  copy that a person wrote.

An earlier translator, `aihc-lean`, reads the surface syntax. The proofs do not
use it any more, and `check.sh` does not run it. It does not support the present
`aihc-base`. A later change will remove it.

This is not a part of the compiler, and CI does not run it.

## Directories

| Directory | Contents | Origin |
| --- | --- | --- |
| `source/` | The optimization (`OPTIMIZATION.md`), and the directories below | By hand |
| `source/program/` | The program that reaches the simplifier, and `lean-settings.txt` with the functions to translate | By hand |
| `source/fc-translator/` | The translator from System FC | By hand |
| `whole/` | The Lean code of the simplifier and of all its library code | `aihc-fc-lean`, not in the repository |
| `runtime/Primop.lean`, `runtime/External/` | The primitive operations, `memcmp`, `listArray`, and `accumArray` for `whole/` | By hand, trusted |
| `runtime/Primop/Recursion.lean` | The rules for recursive functions | By hand, checked by Lean |
| `model/` | The GRIN machine | By hand, trusted |
| `proofs/` | The theorems and their explanation | By hand, checked by Lean |
| `tests/` | Examples, the comparison with Haskell, and the axiom check | By hand |
| `tests/Whole/` | `Fixtures.lean`, `Random.lean`, and `Runs.lean` have the test data | `aihc-lean-compare`, not in the repository |
| `scripts/` | The commands below | By hand |
| `source/translator/`, `source/slice/`, `runtime/Hs.lean`, `runtime/Hs/`, `tests/Compare/`, `scripts/regenerate.sh` | The earlier translator and its tests | By hand, not used |

Start with `source/OPTIMIZATION.md`, `model/README.md`, and `proofs/README.md`.
The last theorem of `proofs/Grin/WholeProgram.lean` is the main result.

## Commands

You need `nix`. Do all steps:

```bash
research/lean-grin/scripts/check.sh
```

The script has three steps, and you can also run each step:

| Script | Work | Time |
| --- | --- | --- |
| `whole.sh` | Translate the whole program to `whole/` | 1 minute |
| `compare.sh` | Run the Haskell simplifier and the Haskell interpreter, and write the test data | 10 seconds |
| `lean.sh` | Check the proofs and the tests | 70 seconds |

The first run of `whole.sh` builds the compiler of this checkout. This takes
some minutes. `lean.sh` also prints how many functions of the fixtures the theorem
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
def Aihc.Grin.Simplify.isEvaluated (x : Aihc.Grin.Simplify.Env) (y : Aihc.Grin.Syntax.GrinValue) : Option GHC.Types.Bool :=
  Option.bind (Aihc.Grin.Simplify.knownNode x y) fun v =>
  match v with
  | GHC.Prim.Base.Maybe.Just node => some (Aihc.Grin.Simplify.isValueNode node)
  | GHC.Prim.Base.Maybe.Nothing =>
    (match y with
     | Aihc.Grin.Syntax.GrinValue.GrinVarValue var =>
       Data.Set.Internal.«member.go»
         Aihc.Grin.Syntax.GrinVar
         Aihc.Grin.Syntax.«$fOrdGrinVar»
         var
         (Aihc.Grin.Simplify.envEvaluated x)
     | _ => some GHC.Types.Bool.False)
```

The result has the type `Option`, because `none` is an error or an endless loop.

## Limits

- The main theorem includes binds, `case`, stores, evaluations, and direct
  calls. It does not include inlined functions, `apply`, or box workers. It
  includes 41 of the 86 function bodies in the fixtures.
- The size of a function body has a limit of 2^58. `proofs/README.md` has all
  preconditions.
- The translator, `runtime/Primop.lean`, `runtime/External/`, and the model are
  trusted.
- The comparison with Haskell is a test, and not a proof.
