# Reference counts in place of the garbage collector

This document gives the results of an experiment.
The question is: can AIHC use reference counts in place of its garbage collector?
Finalizers, weak references, STM, and compact regions are not part of the experiment.

The experiment has two parts:

- The GRIN interpreter frees each object whose count gets to zero.
  This part shows that the counts are correct, and it finds the cycles.
- Native programs can do all count operations, but the garbage collector still frees the memory.
  This part measures the cost of the counts. See "Native programs" below.

A normal build does not use reference counts.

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
- In native code, the counts make `aihc` approximately two times slower.
  The garbage collector uses only 13% to 18% of the time of `aihc`.
  Thus, reference counts with this design cannot be faster than the collector.
- Many thunks are unique.
  Such a thunk needs no update, and its memory is immediately available again.

## Native programs

The environment variable `AIHC_REFERENCE_COUNTS` selects the counts when `aihc` compiles a program:

| Value | Program |
| --- | --- |
| not set, or `0` | The normal program |
| `1` | The compiled code does the count operations inline. |
| `check` | Each operation calls the runtime, which finds the wrong counts and the leaks. |

Each object has one more word, its count, directly before its header.
All counted objects are in one range of addresses, so one shift and one comparison find a static object.
The collector still runs and frees the memory.
When it finds a dead object in a checked program, it compares the count with zero.

### Correctness

A checked `aihc` compiled `aihc-prim` with `-O0`:

| Number | Value |
| --- | ---: |
| Wrong counts | 0 |
| Freed objects | 318,680,204 |
| `dup`, `drop`, and `open` operations | 5,557,913,808 |
| Leaked objects | 8,033,679 |
| Leaked words | 41,545,124 |

The leak is 332 MB of the 12.2 GB that the program allocated.
A leaked object is a dead object with a count above zero.
Most leaked objects are nodes of `Data.Map` and `Data.IntMap`.
The cause of these leaks is not known.
In small programs, the leaks came from top-level values, STM records, and closures without fields.
The collector can free a top-level value that the program does not use again, but a count cannot show this.

### Cost

Two builds of `aihc` with `-O1` compiled the same packages with one capability.
The difference between the builds is only the counts.
The CPU time includes the C compilers that `aihc` starts.
Each time is the minimum of the runs.

| Package | Runs | CPU time without counts | CPU time with counts | Factor |
| --- | ---: | ---: | ---: | ---: |
| `aihc-prim`, `-O0` | 3 | 17.4 s | 32.8 s | 1.9 |
| `splitmix`, `-O1` | 3 | 2.9 s | 5.6 s | 1.9 |
| `parsec`, `-O1` | 2 without, 3 with | 17.8 s | 45.3 s | 2.6 |
| `text`, `-O1` | 1 | 77.5 s | 142.6 s | 1.8 |

| Package | GC time without counts | Allocation | Maximum live memory |
| --- | ---: | ---: | ---: |
| `aihc-prim` | 2.5 s | 9.5 GB to 12.2 GB | 441 MB to 676 MB |
| `splitmix` | 0.5 s | 2.4 GB to 3.1 GB | 112 MB to 177 MB |
| `parsec` | 2.3 s | 14.1 GB to 17.8 GB | 259 MB to 402 MB |
| `text` | 8.5 s | 43.1 GB to 54.3 GB | 390 MB to 531 MB |

A profile of the `parsec` compile shows where the additional 26 s go.
The runtime functions that free objects use approximately 4 s.
Almost all of the other time is in the compiled code, which does the count operations inline.

The collector still runs in these programs, so they pay for both systems.
But a system without the collector saves at most the GC time.
It also needs an allocator with free lists, which is slower than the present allocation.

### Limits of the native part

- The counts are not atomic. Use one capability.
- The target `wasm32-wasip3` and the option `--no-pie` do not support the counts.
- The macOS target was not tested.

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
