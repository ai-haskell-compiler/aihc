# Era heap census design

This page gives the design of the era heap census.
The RTS option `-he` selects it, as in GHC 9.10.

## Problem

The `-hT` census and the `-hi` census show the objects that are live.
They do not show when the program made these objects.

A lazy leak keeps old data live.
For example, the FC pass driver kept the constructors of the earlier passes live until PR #4194.
The live heap was 7 GB, but `-hT` showed only a large `CONSTR` band.

The era census gives each object the number of the era of its allocation.
The program sets the era.
Then the census shows such a leak directly, for example "the objects of era 3 are live in era 20".

## Interface

The module `GHC.Profiling.Eras` of `aihc-base` has the three calls of GHC:

| Call | Effect |
| --- | --- |
| `setUserEra :: Word -> IO ()` | Set the era. |
| `getUserEra :: IO Word` | Get the era. |
| `incrementUserEra :: Word -> IO Word` | Add a number to the era, and give the new era. |

The era starts at one.
Era zero is for objects that have no era, for example static objects.
An object that the program makes after `setUserEra 0` also has era zero.

The calls are in all builds.
A build without `--profile` keeps the era, but its objects do not record it.
Thus a program can call them in all builds, and a call costs one memory operation.

The RTS option `-he` writes a census by era.
Each band has the number of an era as its name.
The file has the `.hp` format that `-hT` writes, so hp2ps and eventlog2html can read it.
The options `-i<seconds>` and `-po<stem>` have the same effect as for `-hT`.

## Where the era is

The header of an object is one word.
It holds the address of the info table and two tag bits.
Compiled code reads bytes of the info table through the header without a mask.
Thus the header has no free bits for an era.

A profile build gives each heap object one more word: the era word.
The era word is the last word of the object.
A build without `--profile` does not have the era word.

The last word is better than a word before the header or a word after the header:

- The offsets of the fields do not change.
  Compiled code, the C runtime, and the Lir runtime units read the fields at the same offsets in all builds.
- The address of an object is the address of its header in all builds.
- The payload of a pinned byte array keeps its alignment.
- The collector copies an object word by word.
  When the size of the object includes the era word, the copy includes the era.
  Thus a copy into gen1 and a promotion into gen2 keep the era with no more code.

These objects do not have an era word:

- The frames on the stack of a thread.
  They are not heap objects.
  A frame that `control0#` copies to the heap gets an era word, because that copy is a heap object.
- The static objects.
  They have era zero.
  The census does not count them.

## Cost

In a profile build, each heap object has one more word.
This is eight bytes on a 64-bit target.
An object of two words thus becomes an object of three words.
Each allocation also loads the era and stores it.

In a build without `--profile`, each object has the words that it has now.
The object layout and the code do not change.
The only cost is the global era variable and the calls that the program makes.

## Size rule

The size of a heap object in a profile build is its size in a build without `--profile`, plus one word.
The runtime gets this from one constant:

- The C sources of a profile build have the define `AIHC_HEAP_ERAS`.
  Then `AIHC_ERA_WORDS` is one.
  Otherwise, it is zero.
- The Lir runtime units have the constant `AIHC_ERA_WORDS`.
  The install of a profile build sets it to one.
- The lowering of a profile build has the setting `moduleHeapEras`.

`aihc_value_words` gives the size of a heap object with the era word.
The collector reads the size through `aihc_gc_words`, which also adds the era word.
The functions that give the base size do not add it: `aihc_object_words`, `aihc_byte_array_object_words`, and the record sizes.
A stack walk uses `aihc_frame_words`, which gives the size of a frame without an era word.

## Allocation

Each allocation entry takes the base size of one object.
In a profile build, it gets one more word, and it stores the era in that word:

- `bumpAllocate` and the inline allocations of compiled code.
- `aihc_gc_allocate`, `aihc_gc_allocate_global`, and the pinned allocation entries of the C runtime.
- `aihc_lir_apply_partial` in `aihc_helpers.lir`, which makes the closure of a partial application in the nursery.

The other Lir runtime units allocate through the C entries, so they need no change for an allocation.

An object without its era word is a serious defect.
The census then reads the next word as the era.
With more than one capability, the snapshot of a gen2 cycle walks the nursery of each other capability.
That walk then reads the objects one word off, and the program crashes.

The era is in the global variable `aihc_heap_era`.
An allocation reads it with a plain load.
`incrementUserEra` uses an atomic addition, so two threads do not lose an increment.

## Reservation

A reservation of n words covers at most n objects, because each object has one word or more.
Thus, in a profile build, a reservation of n words takes 2n words of the nursery.
The C runtime doubles the bytes in `aihc_reservation_bytes`.
Compiled code compares the heap limit with 2n words.
It gives n words to the runtime, and the runtime doubles them.

The runtime decides if an object is large from its size with the era word.
The reservation of one object and its allocation thus make the same decision.

## Changes in place

Some operations change an object in place:

- A thunk update to an indirection.
  The indirection keeps the era of the thunk in its era word.
- A shrink of a boxed array or of a byte array.
  The shrink moves the era word to the new end, and it writes zero in the old era word.
  A heap walk skips a zero word.
- A host buffer.
  Its link word comes after the era word.

## Census

The census of `-he` adds the bytes of each object to the band of its era.
It reads the era from the last word of the object.
The bytes of an object include its era word, as in `-hT`.

A program that is not a profile build cannot do this census.
The option `-he` then stops the program with this message:

```text
aihc runtime: the RTS option -he needs a program built with aihc build --profile
```

## Use in the compiler

The compiler increments the era one time for each FC pass in `optimizeFcProgram`.
It also increments the era one time for each backend phase in `compileFcModules`: GRIN, the points-to analysis, and the native object.
An increment is one foreign call that adds one to a variable.
It does not allocate, and it does not evaluate data.
Thus it costs nothing that a measurement can see when the census is off.

Before each increment, the compiler reads the era with `getUserEra`.
If the era is zero, the compiler does not increment it.
The GHC runtime uses era zero to mean that the eras are off.
A GHC build without profiling keeps the era at zero.
In such a build, an era above zero makes the code that GHC generates write the era into a header word that is not there.
This write changes the object after the header, and the compiler crashes.
The aihc runtime starts the era at one, so a compiler that aihc builds increments the era as before.

The compiler imports `incrementUserEra` from `GHC.Profiling.Eras`.
GHC has this module in the package `ghc-experimental`.
Thus the compiler depends on `ghc-experimental`.
When aihc builds the compiler, the core library `aihc-experimental` gives this package.
aihc 1.0.0 is the first release that has `aihc-experimental`.

To examine the memory of the compiler, build it with `--profile`.
Then run it with `+RTS -he -i<seconds>`.
In a whole-program link, the passes run one after the other, so each era is one pass.
When many modules compile at the same time, the eras of their passes mix.
