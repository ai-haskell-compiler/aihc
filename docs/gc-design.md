# Generational incremental garbage collector

This document gives the design of the generational collector in
`core-libs/aihc-rts/native/aihc_gc.c`, which replaced the semispace
collector.

## Goals

- High allocation throughput. The nursery allocation path stays a bump and a
  compare in registers.
- Bounded pauses. Each stop-the-world step has a bound that does not depend
  on the size of the live data.
- One design for all backends. The collector uses no threads and no atomics.
  The AMD64, ARM64, and wasm32 backends run the same code.
- Heap memory close to the live data. The semispace collector needs twice
  the live data.

The collector does not change the GRIN safepoint model. Compiled code reaches
the collector only on the allocation slow path, with precise roots. A loop
that does not allocate does not reach a safepoint. GHC has the same limit.

## Heap layout

The heap is a set of runs of regions of `AIHC_REGION_BYTES`, 64 KiB. The
runtime takes each run from the host as one mapping and reserves no address space in advance.
An aligned run can require a larger mapping.
The region allocator keeps the unused prefix and suffix for reuse.
A large reservation is refused on hosts
with strict overcommit, under address space limits, and in some hardened
container policies, so the design does not depend on one. A region is one
WebAssembly page, so the wasm32 host grows its memory by whole regions, and a
large object wastes at most half a region.

A two-level region table gives the kind of the region that holds an
address. The top level is indexed by the address bits above the leaf, and a
leaf covers 4 GiB with one entry for each region. A lookup is two dependent
loads. The collector pays it only for a pointer outside the spaces it
copies, and the write barrier never pays it, because its test is a range
compare against the nursery. The kinds are:

| Kind | Content | Moves |
| --- | --- | --- |
| `FREE` | No objects | - |
| `NURSERY` | Bump allocated young objects | Yes |
| `GEN1` | Bump allocated objects that survived one collection | Yes |
| `GEN2` | Segments of one size class with a mark bitmap | No |
| `LARGE` | One object of at least `AIHC_LARGE_OBJECT_BYTES`, 32 KiB | No |
| `PINNED` | Pinned byte arrays and host buffers | No |
| `STACK` | Sixteen 4 KiB stack chunks | No |

An address outside every mapping has the kind `OUTSIDE` and names a static
object. The header keeps no generation information. Info tables stay 48
bytes. A released run waits in a free list for reuse. A mapping whose
regions are all free goes back to the host only when the free list holds
more regions than the runs in use, and more than 64 MiB.

A `LARGE` object takes a whole number of regions. A `GEN2` segment is one
block of four regions that holds slots of one size class, with a mark
bitmap of one bit for each slot. Objects above the largest size class go to
`LARGE`. Arrays and
byte arrays already allocate through the runtime, so the runtime selects the
space. Compiled code stores only fixed-size nodes into reserved nursery space.

The machine owns the nursery arena.
The runtime rounds `-A` up to a power of two and aligns the arena to that size.
A smaller heap limit or collector test budget can use part of the aligned window.
The capability reserves nursery space in blocks of 32 KiB by default.
The RTS option `-n<size>` selects the block size.
A block refill extends the allocation limit without a gap or a collection.
A reservation can span several blocks.
The nursery size and fixed allocation charges still determine when a collection is necessary.
The block cursor returns to the start after each collection.

## Generations and policy

| Generation | Collected by | Survivors go to | Size rule |
| --- | --- | --- | --- |
| Nursery | Every minor collection | Gen1, or gen2 with `-B0` | Fixed, option `-A` |
| Gen1 | A minor collection after the `-B` count of collections | Gen2 | Count, option `-B` |
| Gen2 | Incremental mark and sweep | Stay | Growth factor `-F`, limit `-M` |

A minor collection copies live nursery objects into gen1. A survivor stays in
gen1 for `-B` collections. The collection at the end of this time also copies
all live gen1 objects into gen2. The default count is one, so each collection
copies gen1 into gen2. Thus an object survives one collection before it
reaches the non-moving heap. This one aging step limits floating garbage in
gen2, which only a full cycle frees. A count of zero copies live nursery
objects into gen2 directly.

A program can ask for a minor collection with `performMinorGC`. This
collection uses the same `-B` rule as an automatic minor collection. Thus it
also copies gen1 when gen1 has aged. GHC also collects its aged young
objects in `performMinorGC`. If the request copied only the nursery, a value
that survives one request stays in gen1 until an automatic collection.

Gen1 has no byte maximum by default. The runtime has a mechanism for a
maximum with several capabilities, but only the collector fuzz driver uses
it. Refer to "Gen1" in `multi-threaded-rts-design.md`. A copying
generation cannot copy only its oldest part, because younger gen1 objects
name older gen1 objects without a barrier record. Thus a byte maximum is one
pause term. The count rule bounds that term by the survivors of `-B`
collections.

A gen2 cycle starts at a minor collection that empties gen1. It starts when
gen2 is above `-F` times the live gen2 bytes after the last cycle. With
several capabilities, the limit also includes the bytes of each gen1. The
start of a cycle copies each gen1, so the cost of a cycle grows with them.
Without this term, a program with a large gen1 and a small gen2 starts a cycle
after each few megabytes of promotions, and each start copies the large gen1.

A fixed block is a large object or a pinned block. A fixed block never moves,
but it has a generation. A new fixed block is young. A fixed block that
survives a collection goes up one generation, as a copied object does. The
size of gen2 includes the charges of its fixed blocks. The gen2 limit and the
live gen2 bytes after a cycle count these charges. A gen1 fixed block goes
into gen2 with the rest of gen1 after `-B` collections. Thus a dead old fixed
block causes the collection that frees it. It does not wait for the `-M`
limit.

If gen2 reaches the `-M` limit while a cycle is active, the collector finishes
the cycle in one stop-the-world step. This is the only unbounded pause, and it
is the degradation mode. A heap that is still full after it fails as today.

### Soft memory limit

A container gives a process a memory limit, and the host stops a process that
uses more. The two rules above let each generation grow to two times the bytes
that it keeps, and a copy of gen1 needs those bytes one more time. Thus a
program with 600 MiB of live data can use more than 2 GiB.

The soft memory limit makes the collector use more time and less memory when
the process is near the limit of its host. The `-Ms<size>` option sets the soft
limit. Without the option, the soft limit is nine tenths of the memory limit of
the control group of the process, on Linux. A process without such a limit has
no soft limit. `-Ms0` turns the soft limit off.

The collector compares the soft limit with the private bytes of the process.
These are the resident bytes without the pages of files, because the host can
drop those pages. The collector reads this figure only after each cheaper test
passed. A process is at its soft limit when the private bytes, and the bytes
that the next step needs, are at the soft limit or above it.

At the soft limit, three rules change:

- With several capabilities, gen1 does not wait until it has doubled. A
  collection copies gen1 when it holds one eighth more than its last copy
  kept, and at least four nurseries more. The test adds the kept bytes to the
  private bytes, because the copy needs them one more time.
- A gen2 cycle starts when gen2 holds one eighth more than the last cycle
  kept, and at least the gen2 minimum more.
- After a collection that copied gen1, the free list gives its pages back to
  the host, when it holds 16 MiB or more.

The soft limit is not a guarantee. A copying collection needs its survivors
two times, and no rule changes that. A program whose live data does not fit
continues above the soft limit, and the host can stop it. The `-M` limit
stays the limit that stops the program itself.

The statistic `gc_soft_limit_count` counts the gen1 copies and the gen2 cycles
that started early because of the soft limit.

For the `-O2` build of `aihc-parser-stackage` in a control group of 2 GiB with
4 capabilities, the host stopped the compiler without the soft limit. With the
soft limit, three of three builds completed. The largest resident memory was
1,914 MiB to 2,068 MiB, files included, and about 60 collections started early.

## Minor collection

A minor collection is a Cheney copy. Its roots are:

- The spilled roots of the safepoint and the machine roots that
  `aihc_visit_roots` names today.
- The young stack chunks. See the next section.
- The remembered set. See the write barrier section.
- The dirty cards of large pointer arrays.

The copy applies promotion by reference. When the collector scans an object
of generation g, it evacuates each referent into a generation that is not
below g. Thus an old object points only at old objects after one scan, and
its remembered-set entry is dropped.

A mutable object is the exception, as in GHC. The referents of a mutable
array, a mutable variable, or an MVar age as other survivors do. While a
referent is younger than the object, the object stays in the remembered set.
Without this exception, each value that a program stores into an old
variable goes into gen2 at the next collection, and only a gen2 cycle frees
it after the next store. With several capabilities, gen2 is global and names
no object of a local heap, thus a mutable object of gen2 keeps the floor g.
A frame makes no demand either. See the next section.

Heap indirections are followed and not copied, as today. An indirection in
gen2 stays until its sweep, because gen2 does not move objects.

Static objects are old. A minor collection does not walk static reference
tables and does not build the static address set. An updated CAF enters the
remembered set through the update barrier. Only a gen2 cycle traces static
objects through their tables.

Objects copied into gen2 during an active cycle are allocated marked.

## Stack chunks as generational objects

Frames are write-once. The runtime writes the fields of a frame directly after
its push and never again. A restored captured continuation is a new push. This
property lets the collector treat a stack chunk as an object with an age.

Each 4 KiB stack chunk header gets one generation byte. The rules are:

- Frames pushed since the last collection are young. The top chunk of the
  running thread is always young. A thread switch marks the top chunk of the
  new running thread young in the scheduler, which already runs in C.
- A collection of the generations up to g walks each live stack from its top
  frame. It scans each chunk of generation g or below. The referents of its
  frames age as other survivors do: a frame does not put them into an older
  generation. The collection labels the chunk g plus one, or the youngest
  generation that its frames name when that is lower. The walk stops at the
  first older chunk.
- A frame names the thunks under evaluation. If a frame put such a thunk
  into gen2, the update of the thunk would put its value into gen2 through
  the remembered set. Each new cell of a lazy list that the thunk produces
  would then go to gen2, until a gen2 cycle found the thunk dead.
- A pop into a lower chunk labels that chunk young. New frames then overwrite
  the space above the entered frame.

Young chunks are always a contiguous top segment of a stack. A lower chunk
becomes young only through a pop into it, and that pop releases every chunk
above it. Thus the walk rule is complete.

The pop detection is the one new hot-path cost. The continue helpers compute
the stack limit of the entered frame in `Aihc.Lir.Lower`. One compare against
the previous limit and a cold runtime call on change covers it. A forward frame
at each chunk boundary has no cost in the inline return, which does not
compare chunks. The continue helper follows the forward frame and sets the
limit. Continuation capture skips the forward frames of
the runtime, and a resume makes its own.

The worst case stack cost of a minor collection is one chunk for each live
thread plus the young chunks. A collection scans the frames of a young chunk
from the frame it reaches down to the frames it scanned before, and the chunk
records that frame. Thus no frame enters an address set.

## Write barrier

Constructors are initialized in reserved nursery space, so allocation has no
barrier. Pointer stores into existing objects happen at these sites:

| Site | Where |
| --- | --- |
| `writeArray#`, `writeSmallArray#`, `writeMutVar#`, and the CAS primitives | Inline stores in `Aihc.Lir.Lower.Primitive` |
| Thunk update | `aihc_update_blackhole_inline` in `aihc_helpers.lir` |
| MVar, TVar, transaction log, blackhole waiter, IO request, and thread fields | C functions in `aihc_runtime.c` |
| Global and CAF updates | `aihc_update` and the globals array |

The fast path tests whether the object is in the nursery of the active capability.
Compiled code reads the capability from the stack chunk header.
It reads the aligned nursery base and size from that capability.
The test uses an exclusive or with the base and an unsigned compare against the size.
The base stays valid when the heap pointer equals the nursery end.
Nursery objects are the common case for mutable stores and thunk updates.
Every other object takes a cold path. The cold path is a runtime call. The call takes the object and the field index, or the
whole object for an update.

The cold path does two independent things:

- **Remembered set.** The object enters the remembered set. The set is a
  list without a membership bit: a hot object enters it at every store, and
  the list is compacted when it is full and before a collection scans it.
  Header bit 1 is taken by the forwarding pattern of a copied object. A
  large pointer array marks the card of the field as well, and a collection
  scans only its dirty cards. Each group of 64 cards has one more byte,
  which the barrier sets when a card of the group turns dirty. The
  collection reads only the cards of the dirty groups, so its cost does not
  increase with the length of the array.
- **Deletion barrier.** If a gen2 cycle is active and the object is in gen2
  or static, the old value of the field goes to the mark buffer. A thunk
  update pushes every pointer field of the thunk, because the update deletes
  all of them at once.

Deletions in young objects need no shading. The snapshot happens when the
young generations are empty, so every young object is newer than the snapshot
and cannot hold the last snapshot path to an object.

Both buffers are plain arrays. A full buffer triggers a collection or a mark
slice, which bounds their memory.

## Incremental marking of gen2

Gen2 is a snapshot-at-the-beginning mark and sweep collector. Marking runs in
slices on the mutator thread. No other thread exists.

**Snapshot.** The cycle starts at the end of a collection that copied gen1
into gen2. At that instant gen1 holds only the survivors of the nursery, and
every other live object is in gen2, in `LARGE`, in `PINNED`, in a stack chunk,
or static. The collector pushes the machine roots and the globals to the mark
stack. It scans the gen1 objects and the young pinned blocks as roots too:
they are older than the snapshot and the barrier does not shade young
objects. This work is bounded by the nursery size. It scans the top chunk of
every live stack at once, which is bounded. It defers lower chunks: the marker
scans them in later slices, and a pop into a deferred chunk scans it in the
pop runtime call before the mutator can overwrite a frame. Static objects are
traced through their static reference tables as ordinary mark work.

**Slices.** A slice runs at the end of each minor collection and when the mark
buffer is full. It pops the mark stack and the mark buffer, marks each object
in its segment bitmap or its region table entry, and pushes its pointer
fields. A slice stops at a byte budget. Objects promoted into gen2 during the
cycle are allocated marked and are not pushed.

**Pacing.** Each slice does mark work of `-k` times the bytes promoted into
gen2 since the last slice, with a floor and the slice cap. The default factor
finishes a cycle before gen2 grows by the `-F` factor again.

**Termination.** The cycle ends at a slice that finds the mark stack and the
mark buffer empty. No final stop-the-world phase exists. Roots that change
after the snapshot reference objects that are either newer than the snapshot
or reachable at the snapshot, and the barrier covers every deletion.

**Exact collections.** An incremental cycle also keeps garbage: all
promotions of the cycle, and all objects that a dead young object names at
the snapshot. One dead cell of a lazy list keeps the consumed part of the list
after it. In one test of the Parun test suite, a cycle kept 811 MB, but a full
collection found 77 MB. The next limit is a multiple of the kept bytes, so
gen2 grew in each cycle. Thus a full collection follows a cycle that kept more
than two times the bytes of the last full collection. The rule does not apply
to a cycle that kept less than 128 MiB. A program whose live data grows has
one such pause for each doubling of the data. The rule applies only with one
capability. With workers, each capability collects its local heap for the
snapshot, so a dead young object keeps no gen2 object. See "Implementation status" in
multi-threaded-rts-design.md.

**Weak references.** At the end of the cycle, stable names with an unmarked
referent and unmarked pinned blocks are dropped. The lists are short, and the work is one bounded slice.

**Sweep.** The mark bitmap of a segment becomes its free map. A segment is
swept when the promotion allocator takes it, and each collection sweeps a
bounded slice of the rest, so sweep work is paced by promotion and by
collections. Unmarked `LARGE` regions return to `FREE` at the end of the
cycle.

**Free slots during a cycle.** While a cycle marks, the promotion allocator
usually takes only new segments. It does not use the free slots of the
segments that the last sweep visited. This rule has no limit for the memory.
If most promotions occur during a cycle, a small number of live objects can
hold each new segment. If the cycles are close together, the lazy sweep does
not reach all of the segments before the next cycle.

The Parun test suite showed this growth in December 2026. Its gen2 segments
took 4,797 MB for 343 MB of occupied slots. At the start of a cycle, 2,926 of
3,917 unswept segments were less than 10% full.

Thus a sparse gen2 uses its free slots. Gen2 is sparse when its segments take
64 MiB or more, and at least 1.5 times the bytes of its occupied slots. Then
`aihc_gen2_reuse` sweeps all of the unswept segments before the cycle, and
the cycle fills the available segments. The two steps are necessary together.
The table gives the resident memory of the first 100 seconds of the
`Parun.Oracle.Syntax.` tests, with the same test order:

| Collector | Resident memory |
| --- | --- |
| New segments only | 6,686 MB |
| Full sweep before each cycle only | 6,625 MB |
| Free slots only | 5,612 MB |
| Full sweep and free slots, when gen2 is sparse | 2,371 MB |

The full sweep reads and writes the headers of the unswept segments in one
pause. Only a sparse gen2 has this pause.

Two changes that always use the free slots were measured in December 2026 and
rejected:

- Change A uses each free slot of these segments.
- Change B uses only the segments with half of their slots free or more.

| Program | Measure | Base | Change A | Change B |
| --- | --- | --- | --- | --- |
| Compile of `aihc-resolve` and `aihc-tc`, `-N1` | Resident memory | 1,009 MB | 890 MB | 887 MB |
| The same compile | CPU time outside the collection pauses | 229.5 s | 235.8 s | 237.5 s |
| Large map with random updates, `-N1` | Largest gen2 | 1,209 MB | See below | 503 MB |
| 64 shared maps with random updates, `-N4` | Largest gen2 | 2,061 MB | 1,288 MB | 1,583 MB |

The values are means or medians of 2 to 6 runs. For the large map, change A
was measured on an older base only, where it decreased gen2 from 1,085 MB to
481 MB. The gain is memory for programs that replace much old data. The cost
is time in the compiler. Change A was slower in 8 of 9 pairs of this compile,
with a mean of 4.4%. Change B was slower in 3 of 4 pairs, with a mean of 3.5%
and a median of 1.5%. The noise of the machine is of the same size, so the
exact cost is not known.

To repeat change A, change these functions of `aihc_gc.c`:

- `aihc_gen2_begin_marking` keeps the current and the available segments on the
  available list. Only full segments go to the unswept list.
- `aihc_class_next_segment` gives an available segment the epoch of the active
  cycle, clears its marks, and sets a `reused` flag in its header.
- `aihc_gen2_allocate` puts a full segment with this flag on the unswept list,
  because the segment can hold old dead objects.
- `aihc_cycle_finish` puts the available segments and the current segments with
  this flag on the unswept list before the cycle ends.

For change B, `aihc_gen2_begin_marking` also puts each available segment with
more than half of its slots occupied on the unswept list.

The cause is not known. `cachegrind` shows 0.03% more instructions and no more
cache misses for the compile of `aihc-resolve` with change A. That compile
uses few free slots. It is possible that the objects of one collection are
farther apart in memory. Before a new attempt, measure the instructions and
the cache misses of the compile of `aihc-tc`.

## Pause bound

A minor collection costs the sum of these terms:

| Term | Bound |
| --- | --- |
| Copy of live young objects | Nursery size times the `-B` count plus one |
| Root scan | Machine roots plus remembered set plus dirty cards |
| Stack scan | One chunk for each live thread plus young chunks, which the nursery size bounds |
| Mark slice | The slice cap |

No term depends on the live data in gen2, on the depth of a stack, or on the
size of a large object. Three steps are the exceptions. Two
of them are full collections: the degradation mode, and the exact collection of
an inflated gen2. The third step is the sweep of a sparse gen2 before a cycle,
which visits each unswept segment.

A stack growth charges each new young chunk to the nursery, as a large object
does. The charge lowers the heap limit, and the push loads the heap limit
again. When the charges use the nursery, the limit goes below the nursery
start. The backend puts a check of the stack chunk before the first frame
push of a function. The cold path of that check collects when the limit is
below the heap pointer. The evaluation helper checks the limit when its
update frame grows the stack. Thus a recursion collects after about one nursery of young chunks,
also when it does not allocate. Without this charge, a deep recursion between
two collections made the next minor collection scan the whole stack.

The charge counts a chunk once for each collection, so a push and a pop
across one chunk boundary do not collect again and again. The first charge
after a collection does not collect, so each collection is followed by at
least one chunk of stack growth.

## Options and statistics

| Option | Meaning | Default |
| --- | --- | --- |
| `-A<size>` | Nursery size, rounded up to a power of two | Decided by measurement, 1 MiB or 4 MiB |
| `-n<size>` | Nursery block size, zero selects the default | 32 KiB |
| `-R<size>` | Barrier work between two collections of a capability | The nursery size |
| `-B<count>` | Collections that a survivor stays in gen1, zero for none | 1 |
| `-F<factor>` | Gen2 growth factor between cycles | 2 |
| `-k<factor>` | Mark work for each byte promoted into gen2 | 2 |
| `-M<size>` | Heap limit, as today | Off |
| `-Ms<size>` | Soft memory limit, zero for none | Nine tenths of the memory limit of the host |

The statistics file has `gc_max_pause_ns`, the longest collection, and
`live_bytes`, the occupied space after the last collection. It gains the
number of minor collections, the number of gen1 promotions, the number of gen2
cycles, and the bytes of each generation after the last collection.

## Changes outside the runtime

- `Aihc.Lir.Lower` emits the barrier fast path at the array and MutVar store
  sites and the limit compare in the continue helpers. All backends consume
  Lir, so no backend changes.
- `aihc_helpers.lir` emits the barrier fast path in the inline update.
- `aihc_constants.lir` and `Aihc.Lir.Lower` share the new region constants as
  they share the stack chunk constants today.
- The GC fuzz driver in `bin/aihc/compiler/native/test/gc-fuzz` plays
  compiled code for several threads with real stacks. Its model checks
  reachability, not policy. The verifier in `aihc_gc.c`, built under
  `AIHC_GC_VERIFY`, checks the invariants of the collector after each
  collection. See the fuzz test section of `docs/native-runtime-objects.md`.

## Build order

1. **Measurement.** Add the longest pause and the live bytes to the
   statistics file. Add four GC workloads under `examples/gc-*`: allocation
   heavy, large live set, deep stack, and mutable arrays.
2. **Regions.** Add the reservation, the region table, `LARGE`, `PINNED`, and
   `STACK` regions. Keep semispace semantics. The fuzz model stays valid.
   The semispace collector keeps a large object on its pinned list, so one
   sweep covers both. Pinned byte arrays below the large bound stay C
   allocations until the segment allocator of step 4 exists.
3. **Generations.** Add the nursery, gen1, the write barrier, the
   remembered set, the CAF list, and the stack chunk generations. Gen2 is a
   copying generation collected stop-the-world in this step, so the fuzz
   model validates the barrier before the segment allocator exists. Cards
   for large pointer arrays wait for step 4. The implemented details are in
   the generations section of `docs/native-runtime-objects.md`.
4. **Non-moving gen2.** Add segments, bitmaps, stop-the-world marking, and
   lazy sweep. Cards for large pointer arrays belong to this step. The
   implemented details are in the gen2 segments section of
   `docs/native-runtime-objects.md`.
5. **Incremental marking.** Add the deletion barrier, the snapshot, slices,
   pacing, and the deferred chunk scan. The implemented details are in the
   gen2 cycles section of `docs/native-runtime-objects.md`.
6. **Policy.** Set the defaults from the measurements.

Each step leaves the compiler shippable and is its own PR series.

## Open points

- The nursery default. The measurements of step 1 decide between 1 MiB and
  4 MiB.
- The pop detection. The continue helpers compare the chunk of the entered
  frame with the previous one, and the inline return of compiled code does
  not: a chunk boundary has a forward frame, which goes to the helpers.
- The size classes of gen2 and the large object threshold. The object size
  distribution of the compile workloads in the benchmarks suite decides them.
