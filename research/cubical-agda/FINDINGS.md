# A queue with proofs in Cubical Agda

This is step 0 of the [design for cubical types](../../docs/design/cubical-types.md).
Its question is:

> Do cubical proofs help in a Haskell package?

This is not a part of the compiler, and CI does not run it.

## Summary

- `aihc` compiles a Haskell package with code and proofs from Cubical Agda. The compiler needs no change.
- The property tests found 5 of 7 defects. The plain proofs found 6, and the cubical proofs found all 7.
- The constructor of paths gives the advantage. Each function on the queue must obey it, also a function without a test or a law.
- Univalence gives no defect that the other methods do not find. It gives a stronger law.
- The proofs have a cost. The Agda code for the queue has 63 lines with its proofs, and the Haskell code has 14 lines.
- The program with the Agda queue is about four times slower than the program with the Haskell queue at `-O2`.

The queue is small, and one author wrote all versions. This is not sufficient evidence for a large package.

## The files

| File | Content | Lines of code |
| --- | --- | --- |
| `agda/Queue.agda` | The queue with a constructor of paths, and its proofs | 63 |
| `agda/Laws.agda` | The laws. They use univalence | 79 |
| `agda/Plain.agda` | The same queue and its laws, without cubical types | 97 |
| `package/src` | The Haskell module for the package | 13 |
| `package/tests/PlainQueue.hs` | The same queue in Haskell | 14 |
| `package/tests/Test.hs` | The property tests for the two Haskell interfaces | 51 |

The numbers do not include empty lines and comments. In `Queue.agda`, approximately half of the lines are proofs.

`scripts/check.sh` checks the proofs, compiles the package with `--lint`, and compares the output of the tests.
`scripts/defects.sh` puts the defects into each version. Each script needs less than 5 s when the dependencies are in the store.

## The queue

The queue has two lists. Many pairs of lists are the same queue, and the constructor `move` says this:

```agda
data Queue (A : Type) : Type where
  pair    : (front back : List A) → Queue A
  @0 move : (front : List A) (y : A) (back : List A) →
            pair front (y ∷ back) ≡ pair (front ++ reverse (y ∷ back)) []
```

Each function on `Queue` must give the same result for the two sides of `move`.
`@0` shows that `move` has no code. The Haskell type has only the constructor for `pair`.

`Laws.agda` proves `specification A ≡ twoLists A`. The specification is a list with a slow `insert`.
The law says that the queue and its specification are equal, also their types. This needs univalence.
Thus each property of the specification is a property of the queue, and `queueOrder` is an example.

`Plain.agda` has no constructor of paths. It proves one law for each operation.
It also proves that each sequence of operations removes the same elements.
The property tests examine the same statement for 1,000 random sequences.

## The defects

| Defect | Property tests | Plain proofs | `Queue.agda` | `Laws.agda` |
| --- | --- | --- | --- | --- |
| 1. A new element goes to the front | Found | Found | Not found | Found |
| 2. A new element is lost | Found | Found | Not found | Found |
| 3. The back list is not reversed | Found | Found | Found | Found |
| 4. The back list is lost | Found | Found | Found | Found |
| 5. The queue looks empty too early | Found | Found | Found | Found |
| 6. The order is wrong after 1,000 elements | Not found | Found | Found | Found |
| 7. A new function sees only the front list | Not found | Not found | Found | Found |

- **Defects 1 and 2** obey `move`, thus the constructor of paths alone is not sufficient. The laws are necessary.
- **Defect 6** needs 1,002 elements in the queue. Random sequences seldom give so many.
  A test with 1,002 inserts finds it, but a person must know that this number is important.
- **Defect 7** is a function `isEmpty` that examines only `front`. It has no test and no law.
  Only the type with `move` asks for a proof there.

The author of the proofs selected the defects. Thus the numbers show types of defects, and they are not a statistic.

No method finds a slow function.
Agda accepted an `enqueue` that copies the complete queue, with a change of one line in the laws.

## The cost of a correct change

Agda also rejects a correct change until it has new proofs.
The correct form of defect 6 moves `back` to `front` in the correct order. The property tests need no change.
`Queue.agda` needed 16 new or changed lines, `Plain.agda` needed 19, and `Laws.agda` needed none.

## The boundary with Haskell

Agda writes the Haskell type of each function that has a `COMPILE GHC` pragma.
It also writes a check that the Haskell data type agrees with the Agda data type.
`aihc` compares these types with the types in `Data.Queue`. Thus the package has no `unsafeCoerce` by hand.

Two parts stay without a check:

- `Data.Queue` must hide the constructor. Agda does not know the export list.
- A value from Haskell can be `undefined`. Agda does not examine this, as the design document shows.

The option `--safe` refuses axioms, but it also refuses the pragmas.
Thus `scripts/check.sh` checks a copy without the pragmas with `--safe`.

## The run time

The benchmark puts 20,000,000 numbers through a queue with 1,000 elements.
The table gives the shortest user time of five runs.

| Version | `-O1` | `-O2` |
| --- | --- | --- |
| Haskell from Agda | 0.78 s | 0.37 s |
| Haskell from Agda, exported functions with arguments | 0.64 s | 0.30 s |
| Haskell | 0.11 s | 0.08 s |

Agda writes `unsafeCoerce` in almost each expression. It also writes `enqueue = coe d_enqueue` for an exported function.
`aihc` does not see through this cast, thus each step makes a thunk for `enqueue`.
The second line shows the time with a change by hand: `enqueue _ x q = coe (d_enqueue () (coe x) (coe q))`.
It removes only a small part of the difference. The other casts remain.

## The answer to the question

For this queue, the answer is yes for constructors of paths, and it is not clear for univalence.

- A constructor of paths finds a type of defect that tests and plain laws do not find without more work by a person.
- Univalence gives one short statement for all operations. But the plain laws found the same defects in the operations.
- The cost is high for a small package: more lines, new proofs for a correct change, and slower code.

Thus a language with quotients is the useful part. The design document has the results for the next steps.
