# Reference counts in place of the garbage collector

This document gives the results of an experiment.
The question is: can AIHC use reference counts in place of its garbage collector?
Finalizers, weak references, STM, and compact regions are not part of the experiment.

The experiment changes only the GRIN interpreter.
The native backends and the runtime system do not use reference counts.

## Design

`Aihc.Grin.RefCount` puts explicit operations into a GRIN program before CPS conversion.
Each variable owns one reference.
Each path consumes each owned reference exactly one time.
A primitive borrows its arguments, except the arguments that it stores.

The interpreter obeys the operations, and it really frees each object whose count gets to zero.
Thus, a count that is too low stops the program with a use after free.
At the end, the interpreter compares each count with the references that exist.
`WrongCounts` gives the number of differences, and it must be zero.

### Thunks

- If a thunk is unique when a program evaluates it, no other object can see its value.
  The interpreter moves the captured values out, frees the thunk, and pushes no update frame.
- If a thunk is shared, the interpreter moves the captured values out and marks the thunk as a black hole.
  Then, it updates the thunk with the value.

### Cycles

A strict language with no mutable references cannot make a cycle.
Haskell can, in these ways:

| Source of the cycle | Treatment in the experiment |
| --- | --- |
| A recursive group of closures and constructors | The group shares one count, and it is freed as one object. |
| A recursive group with a thunk | The objects get the cyclic bit. They can leak. |
| A mutable object | The object gets the cyclic bit. It can leak. |

An object also gets the cyclic bit if it refers to an object with the bit when it is allocated.

The bit does not find all members of a cycle.
A thunk without the bit can get a new mutable object as its value.
Then, the program can write the thunk into that mutable object.
The `hole` program below shows this: 300 of the 500 objects in its cycles do not have the bit.
But each cycle has at least one object with the bit.
Thus, a cycle collector can start at the objects with the bit, but it must examine objects without the bit too.

## Results

Each program is a full program, from a build with `-O2 --keep-grin`.
"Updates" is the number of count updates for each allocated object.
"Unique" is the part of the evaluated thunks that are unique.
"Bit" is the part of the allocated objects that have the cyclic bit.
"Leak" is the part of the allocated words that stay in memory as unreachable objects.

| Program | Objects | Updates | Unique | Bit | Leak |
| --- | ---: | ---: | ---: | ---: | ---: |
| `compiler`: the GRIN parser, then the reference count pass | 720,804 | 2.97 | 44% | 0% | 0% |
| `primes`: a lazy list of primes | 126,557 | 2.76 | 97% | 0% | 0% |
| `maps`: `Data.Map` | 62,786 | 0.77 | 66% | 0% | 0% |
| `queens`: list comprehensions | 26,903 | 3.24 | >99% | 0% | 0% |
| `state`: a state monad and exceptions | 26,030 | 1.60 | 69% | 0% | 0% |
| `hello`: a small program that prints | 635 | 6.38 | 58% | 60% | 0% |
| `fibs`: 200 lists that refer to themselves | 60,600 | 2.96 | 1% | 41% | 3% |
| `ioref`: doubly linked lists of `IORef` | 74,998 | 1.92 | 66% | 80% | 36% |
| `knot`: a lazy array that refers to itself | 26,817 | 10.70 | 1% | 25% | 52% |
| `hole`: thunks in their own `IORef` | 1,299 | 1.69 | 33% | 15% | 33% |

`WrongCounts` is zero for each program.
Only `hello` writes output.
Its handles are mutable objects, so many of its objects have the bit, but none of them leak.

The shared evaluation fixtures also ran with reference counts, 830 runs in total.
Each run gave the correct result, and `WrongCounts` was zero for each run.
In 36 of these runs, some objects leaked.

## Conclusions

- Reference counts operate correctly with lazy evaluation.
  Usual functional programs free all their garbage without a cycle collector.
- Cycles are not rare enough to ignore.
  A lazy array that refers to itself leaked half of its memory, and this style is usual in Haskell.
  Thus, a system with reference counts must also have a cycle collector.
- The cyclic bit can keep the cost of the cycle collector away from pure code.
  The first five programs made no object with the bit.
  But each program that uses a handle makes some.
- The cost is approximately one to three count updates for each object, and more if a program reads shared data.
  The experiment does not measure time.
- Many thunks are unique.
  Such a thunk needs no update, and its memory is immediately available again.

## Limits

- The experiment has no cycle collector.
  It only finds the objects that leak.
- These primitives stop the program: `catch#`, `runRW#`, `keepAlive#`, and `seq#` as direct primitives, and the primitives of STM, weak references, and compact regions.
- The pass does not reuse the memory of a unique object for a new object.
- The pass does not infer borrowed parameters, which can remove many operations.
- The counts are not atomic.
  A runtime system with more than one thread needs atomic updates for shared objects.

## Run the experiment

Build a program with `--keep-grin`:

```bash
aihc build Main.hs -O2 --keep-grin --build-root out
```

Then, give the `plain.grin` file of the program to `aihc-dev`:

```bash
just aihc-dev ref-count out/amd64-linux-gnu/lto/program/plain.grin
```
