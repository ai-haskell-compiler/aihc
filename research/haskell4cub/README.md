# Proofs about System FC in the cubical language

This directory has a research study. Its question is:

> Can the cubical language of `research/cubical` prove that a rewrite rule of
> Haskell is correct?

The answer is yes for the first rule. The study also shows that two rules of the
core libraries are not correct for all programs. The checker needed no change.

This is not a part of the compiler, and CI does not run it. A person wrote all
terms by hand, because there is no translator yet.

## Results

| Rule | Result |
| --- | --- |
| `map f (map g xs) = map (f . g) xs` | Proved, also for bottom and for lists that end in bottom |
| `foldr k z (build g) = g k z` | Refuted for `g = seq` and `k = undefined` |
| The same rule, if `g` obeys its free theorem without `seq` | Proved, for finite approximations of lists |
| `mapFB c (\x -> x) = c` | Refuted for `c = undefined` |

The second result is also true for the compiler. This program prints `True` at
`-O0`, and it stops with an error at `-O1`:

```haskell
print (foldr (undefined :: Int -> Bool -> Bool) True (build seq))
```

The directory `fold-build/` has this program. It also has the same functions
without rules, and they give `True` at the two levels.
[Johann and Voigtländer](https://cs.appstate.edu/johannp/seqFinal.pdf) describe
this problem. GHC has the same rule.

## Two representations of System FC

**The syntax** is in `machine.cub`. It is a data type for terms without types and
coercions, because these have no content at run time. The function `step` is an
abstract machine for lazy evaluation. A state is a term, the thunks of its
variables, and a stack. The machine evaluates a thunk again at each use. This
changes the cost, but it does not change the result of pure code.

**The model** is in `model.cub`. It gives a Cub type to each System FC type, and
the proofs use it:

| System FC | Model |
| --- | --- |
| A lifted type | A type, its bottom, and a test for bottom. `seq` uses the test |
| `a -> b` | Bottom, or a function |
| A data type | The same data type with one more constructor for bottom |
| A type binder of a rule | An argument |
| `rec` | A family. At `n`, it permits `n` nested calls |

The limit `n` has the effect that all functions of the model stop. Thus a proof
is an induction on `n`, and the language needs no general recursion in proofs.

These parts are a design only:

- **Newtypes.** The two sides of the axiom have the same type in the model. Thus
  a cast does nothing.
- **The equality `a ~ b`.** All proofs of this equality are equal in System FC,
  but there are two different paths from `Bool` to `Bool`. Thus GADTs and type
  families need System FC types as data, with a function to the types of the
  model. The file `research/cubical/tests/accept/lambda.cub` uses this method.

## The meaning of "correct"

1. **Equal.** The two sides have a path at each `n`. `map/map` has this property.
   Function extensionality then gives the rule below binders, and `ap` gives it
   in each context of the model.
2. **Equal in the limit.** The two sides need a different number of calls. A
   quotient can make them equal. This level is a design only.
3. **Safe.** The right side gives each Boolean result of the left side, possibly
   with a larger `n`. `fold/build` does not have this property.

## Limits

- No proof connects the model to the machine. Thus the proofs are only about the
  model.
- The model has no `IO`, no exceptions, and no primitive operations. An error and
  an endless loop are equal.
- The model has no data type with a function from its own type, for example
  `newtype D = D (D -> D)`.
- A data type with a polymorphic field needs a larger universe.
- The proofs use no univalence.

## Next steps

1. A translator from the `DeclRule` declarations of System FC to statements in the
   language. Use it for the rules in `GHC.Internal.Base` and `GHC.Internal.List`.
2. The quotient for level 2, and proofs of the rules for `filter`, `take`, and
   `iterate`.
3. A proof that the model agrees with the machine.
4. One extension of the language:
   - [Internal parametricity](https://arxiv.org/abs/2005.11290) could prove the
     free theorem that `fold/build` needs. It uses the same cubes as the language.
   - [Guarded recursion](https://arxiv.org/abs/1606.05223) could replace the limit
     `n`, and it permits data types with a function from their own type.

## Files and commands

| File | Contents |
| --- | --- |
| `model.cub` | The model, and the function `map` |
| `rules.cub` | The proofs about the rules |
| `machine.cub`, `machine.out` | The syntax, the machine, its test programs, and their output |
| `fold-build/` | The Haskell program, and its output at `-O0` and at `-O1` |

You need `nix`. Build the checker, and then check this directory:

```bash
research/cubical/scripts/check.sh
```

```bash
research/haskell4cub/scripts/check.sh
```
