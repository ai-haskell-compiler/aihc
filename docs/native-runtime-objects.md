# Native runtime objects

The Apple ARM64, Linux AMD64, and Linux ARM64 backends share the runtime ABI, C runtime,
constructor/global link layout, and snapshot support from `aihc-native`. All
consume Lir (see `docs/lir.md`); only instruction selection and object
emission belong to the architecture packages.

The two ARM64 targets have one code generator, `Aihc.Arm64.Lir`. Its argument
`NativePlatform` selects the differences:

| Subject | `apple-arm64` | `linux-arm64` |
| --- | --- | --- |
| Object format | Mach-O | ELF |
| C symbol prefix | `_` | None |
| C arguments on the stack | Each argument has its natural size | Each argument has eight bytes |
| Atomic operations | The instructions of ARMv8.1 | Loops of `ldaxr` and `stlxr` |
| Word before a static object | One pad word | None |

`linux-arm64` programs run on each ARMv8.0 processor, for example the
Cortex-A53 and the Cortex-A72. These processors do not have the atomic
instructions of ARMv8.1.

All backends are built on every platform. `aihc build` defaults to the host
target on supported hosts and accepts an explicit target for cross-compilation:

```text
aihc build Main.hs --target apple-arm64
aihc build Main.hs --target linux-amd64
aihc build Main.hs --target linux-arm64
```

The selected target triple is passed to Clang for dependency objects, the
shared runtime, and the final executable. Cross-linking therefore requires a
Clang installation with the corresponding target linker and sysroot.

### Test linux-arm64 with QEMU

An AMD64 Linux host can compile and run `linux-arm64` programs. The `linux-arm64`
development shell has a Clang for the target, its C libraries, and QEMU. The
shell sets `AIHC_LINUX_ARM64_CLANG`, which selects the Clang. It also sets
`AIHC_LINUX_ARM64_RUNNER`, the command with which the test suites run the
programs. Without this variable, a host that is not ARM64 Linux compiles
the programs but does not run them.

This command runs the fixtures of the target:

```bash
nix develop .#linux-arm64 --command aihc test aihc:test:spec --locked --test-option=--pattern=aihc-linux-arm64
```

`scripts/register-qemu-arm64.sh` lets the kernel run ARM64 programs with QEMU.
Thus the host can also run an `aihc` for `linux-arm64`.

CI has two jobs for the target. The first job compiles `aihc` and its test
suite for `linux-arm64` on an AMD64 host. The second job runs on an ARM64
host. It runs the fixtures, the runtime tests, and the examples. See
`scripts/ci-aihc-tests.sh`.

## RTS options

Compiled programs accept RTS options between `+RTS` and `-RTS` arguments.
The runtime removes these arguments before `getArgs` reads the argument vector.
Use `--RTS` to stop RTS option processing for all subsequent arguments.

The `-M<size>` option sets the maximum managed heap size in bytes.
The size accepts an optional `K`, `M`, `G`, or `T` binary unit.
Lower-case units have the same meaning.
The default heap size is unlimited.

The limit bounds the objects of the old generations and the pinned list.
It does not count the nursery, the unused part of a block, collector
metadata, or static objects.
When a collection cannot bring the heap below the limit, the collector runs a
full collection, and the program stops if the heap is still above it.

The `-Ms<size>` option sets the soft memory limit of the process.
The size has the same form as the size of `-M`.
Near this limit, the collector collects earlier, and it gives free memory back to the host.
The program does not stop at this limit.
Without the option, the soft limit is nine tenths of the memory limit of the control group of the process, on Linux.
`-Ms0` turns the soft limit off.
See "Soft memory limit" in `gc-design.md`.

The `-A<size>` option sets the size of the nursery, 4 MiB by default.
The runtime rounds this size up to a power of two and aligns the nursery arena to that size.
The machine owns the arena, and the capability keeps its allocation cursor.
A smaller heap limit can reduce the allocation budget within an aligned window.
The `-n<size>` option sets the nursery block size, 32 KiB by default.
Zero selects the default block size.
A block refill extends the allocation limit without a collection.
Fixed allocations and stack charges share the nursery budget with movable objects.
The `-R<size>` option sets the budget of barrier work between two collections of a capability, the nursery size by default.
The `-N<count>` option gives the machine that many capabilities, at most 256, one by default.
With more than one capability, each capability has a worker on its own OS thread.
A capability with surplus threads pushes threads to an idle capability.
The workers run Haskell threads in parallel, and every collection stops the other workers.
A store of a young value into a global object promotes the value.
A wasm32 host keeps one capability.
The write barrier counts the scan work that it adds: the size of each object that it puts in the remembered set, and one run of 128 elements for each card that it makes dirty.
When the work reaches the budget, the heap limit goes below the nursery, and the next reservation collects instead of a block refill.
A compiled store site loads the heap limit again after its barrier call.
The `-B<count>` option sets the number of collections that a survivor stays in gen1, 1 by default.
The collection at the end of this time copies all of gen1 into gen2.
A count of zero copies the survivors of the nursery into gen2 directly.
The `-F<factor>` option sets the growth of gen2 between two gen2 cycles,
2 by default.
The `-k<factor>` option sets the mark work of a gen2 cycle for each byte
promoted into gen2 since the last slice, 2 by default.
The `wasm32-wasip3` host starts its machine before it parses the arguments,
so a `-A` option takes effect only when the nursery is still empty.

The `-l[classes]` option writes an eventlog in the GHC format, and the
`-ol<file>` option names its file. Refer to "Eventlog" below.

The `-hT`, `-hi`, and `-he` options write a heap profile in the GHC format. The
`-i<seconds>` option sets the census interval, and the `-po<stem>` option
names the file. Refer to "Heap profile" below.

The `-om<file>` option writes the memory log to the file: one line of
memory accounts for each gen2 cycle. GHC has no such option. Refer to
"Memory accounts" below.

The runtime accepts some GHC RTS options and ignores them.
These options tune parts of the GHC runtime that this runtime does not have:

- `-H[size]`, the suggested heap size.
- `-K<size>`, the stack limit. A thread stack has no separate limit.
- `-s`, `-S`, and `-t`, the GHC statistics summary.
  Use the `AIHC_RTS_STATS` environment variable to get the statistics of this runtime.
- `-I<seconds>`, the idle collection delay.
- `-c[n]`, the compacting collection of the oldest generation.
- `-qg`, `-qb`, `-qn`, `-qa`, and `-qm`, the parallel collector and thread placement.

The runtime still checks the size of `-H` and `-K`.
An unknown RTS option stops the program, as in GHC.

Static reference tables determine static object liveness in a full collection.
A smaller collection reaches a static object only through the remembered set.

## Initialization and host scopes

One static machine controls one program heap.
The host initializes this heap before it imports arguments or environment data.
Startup uses explicit root scopes for temporary buffers.
After these scopes end, the runtime copies retained data into movable arrays.
These arrays contain only the retained bytes.
The collector then removes temporary imports.
The machine then applies the parsed heap limit and starts the main thread.
After this transition, the runtime rejects further startup imports.
Retained arguments and environment data count toward this limit.
A limit below the retained startup data causes failure before user code starts.

The machine holds the global table in a managed pinned byte array.
The collector traces each global table slot.
Argument replacement installs an immutable `ByteArray#` as a process root.
It does not allocate or copy the array.
The collector updates this root when the array moves and reclaims previous arrays when they become unreachable.

Normal runtime primitives consume reservations from GRIN safepoints.
They cannot collect inside their C calls.
The scheduler and startup can also establish explicit host safepoints with `AihcRootFrame`.
Each frame publishes all live managed C references before a host call can collect.
The collector updates these reference slots after relocation.
The runtime must reload relocated references from their slots.

`aihc_host_byte_array` requires an active root scope and uses the same heap and statistics as program allocation.
Its pinned buffers hold raw data for host interfaces that need fixed addresses.
Paths and POSIX poll arrays use call scopes.
WASI canonical ABI buffers use a scope that remains active until the asynchronous operation ends.
Generated buffer destructors defer memory reclamation until that scope ends.
Resource destructors still close their host resources.
The next collection can reclaim buffers after their scope ends.
No allocation occurs before GC initialization or outside a reservation or explicit host safepoint.

The collector alone obtains backing storage and metadata from the C allocator.
The runtime has no second heap or general auxiliary allocator.
The thread stacks below are the only other storage, and the collector file owns them too.

## Thread stacks

Continuation frames are not in the managed heap.
Each thread has a stack, and the frames of the thread are on this stack.
A stack is a doubly linked list of chunks.
Each chunk has 4096 bytes and the same alignment.
Thus the chunk of an address is the address with the low 12 bits cleared.
A chunk starts with a 64-byte header: the owner stack, the chunks below and above, the depth of the chunk, its age, and the scan record of the gen2 marking.
The frames of a chunk follow the header.

The stack pointer is the first free byte of the stack of the running thread.
The stack limit is the end of the chunk that holds the byte before the stack pointer.
Compiled code keeps both values in registers and passes them to each function that it transfers control to.
Refer to "Lowering from GC-GRIN" in [lir.md](lir.md).
A push writes the frame at the stack pointer and increases it.
The frame fits when the new stack pointer is not above the stack limit.
If the frame does not fit, `aihc_stack_grow` puts it at the start of the next chunk.
Then the stack limit is the end of that chunk.
A replay reservation also checks the room for the frames that the function pushes after it.
If that check fails, `aihc_heap_collect_replay` continues the stack in the next chunk, and the function runs again.
A new chunk comes from the C allocator, so a push never collects.
The next minor collection scans each young chunk.
Thus `aihc_stack_grow` charges the next chunk to the nursery, as a large object does.
It adds the chunk bytes to `fixed_since_gc` and lowers `heap_limit` by them.
It charges a chunk one time for each collection, so a push and a pop across one boundary do not collect again and again.
After the call, the push loads the heap limit again.
When the charges use the nursery, `heap_limit` goes below the nursery start, and each reservation collects.
The first charge after a collection only empties the room, so each collection is followed by at least one chunk of progress.
The backend checks the stack chunk before the first frame push of a function, and the cold path of that check collects when the charges used the nursery.
A function that cannot run again from its entry only grows the stack, and it does not collect at the push.
Examples are a function with more than 128 arguments, and code that counts edges for the fuzzer.
Thus compiled code collects after about one nursery of stack growth, also when it does not allocate.
A frame push that only goes to an evaluation has a check that does not collect, because `aihc_lir_eval` and `aihc_lir_eval_single_entry` collect at their entry when the heap pointer is above the heap limit.
`aihc_lir_eval` collects in the same condition when its push of an update frame grows the stack.
Refer to "Pause bound" in [gc-design.md](gc-design.md).
A frame keeps the address of its parent in field zero.
A chunk after the first one of a stack starts with a forward frame of two words, which `aihc_stack_grow` writes.
Its parent is the continuation in the chunk below, and the frame that grew the stack takes the forward frame as its parent.
Thus a frame with an entry is always in the chunk of the frame that returns to it.
The inline return of compiled code thus does not compare chunks.
A forward frame goes to a continue helper, which follows it, sets the stack limit of the entered chunk, and makes the chunk young again.
The largest frame has 256 words, so a frame always fits in an empty chunk after its forward frame.

A continue helper sets the stack pointer to the address of the frame that it enters.
This pops the frame and every frame above it.
The stack limit becomes the end of the chunk of that frame.
An application resume sets the stack pointer to the first byte after its continuation.
These two rules are correct because code always pushes a frame directly above its current continuation.
The current continuation is thus always the topmost live frame.

Each stack chunk header has a capability pointer.
The header keeps its 64-byte size.
The depth and collection charge counters each use 32 bits.
Stack growth, chunk entry, scheduler resume, and callback entry set the capability pointer.
Compiled code reads it through the stack limit before a C runtime call.
The capability points to the shared process state in `AihcMachine`.

The capability field `stack_next` holds a copy of the stack pointer.
Compiled code stores the stack pointer there before a runtime call that can read it, such as a collection or a scheduler operation.
The scheduler writes `stack_next` when it selects a thread, and `aihc_lir_resume` loads the stack pointer from there.
The runtime pushes the frames of the list below through `stack_next` while no compiled code runs.
The capability fields `heap_next` and `heap_limit` are the same kind of copy of the heap pointer and the heap limit.

The frame layouts do not change, because each frame has its info table.
The collector finds a live frame through a pointer to it.
It scans the frame in place, together with the live frames below it in its chunk, down to the frames an earlier scan of the same collection covered.
The chunk records the highest frame that the collection scanned it from.
Thus a frame that the collection reaches again costs one compare, and no frame enters a mark set.
Frames do not move, so a pointer to a frame needs no relocation.
A stack stays while the collector retains its thread record.
After each full collection and at the end of each gen2 cycle, the collector releases the stacks of the threads that it did not retain.
A collection of the younger generations keeps every thread record, because each record is in gen2.
It also releases the chunks above the chunk after the running chunk.
When a thread finishes, the runtime releases its stack immediately.
The machine keeps up to 64 released chunks for later growth.

Stack chunks are not in the heap statistics or in the `-M` limit.

The runtime puts these frames on the stack as well:

- The update frame that `aihc_lir_eval` pushes when it enters a thunk.
- The final and top continuations of the main thread, and the thread-done frame at the bottom of each forked thread.
- The stop frame of a foreign callback. The callback runs on the stack of the thread that made the foreign call.
- The frames that a `control0#` resume pushes again.

`control0#` copies the frames between the top and the prompt to the managed heap.
The copies link from the top down, and the lowest copy has a null parent.
The header of a copy is the address of its info table.
A resume pushes new copies of these frames on the stack from the bottom up.
It never writes the heap copies, so a captured continuation can resume any number of times.

## Heap regions

Every managed allocation lives in a run of regions of 64 KiB.
An aligned run can require a larger host mapping.
The region allocator keeps the unused prefix and suffix in its free list.
A two-level region table gives the kind of the region that holds an address.
The top level is indexed by the address bits above the leaf, and a leaf
covers 4 GiB with one entry for each region. The runtime reserves no address
space in advance, so it runs where a large reservation is refused. The
kinds are:

| Kind | Content |
| --- | --- |
| `OUTSIDE` | Memory the runtime did not acquire: static data, C allocations, or the memory of another allocator |
| `FREE` | A region the runtime can acquire |
| `NURSERY` | The nursery |
| `GEN1` | A block of gen1 |
| `GEN2` | A segment of gen2 |
| `FROM1` | A block of gen1 that the running collection copies away |
| `LARGE` | A large object that never moves, with the card table of a boxed array behind it |
| `PINNED` | A large pinned byte array or host buffer |
| `STACK` | Sixteen stack chunks of 4 KiB |
| `COMPACT` | A block of a compact region |
| `COMPACT_IMPORT` | A block of a compact region that an import fills |

A released run waits in a free list for the next run that fits. When every
region of a mapping is free and the free list holds more regions than the
runs in use, and more than 64 MiB, the mapping goes back to the host. Thus
a large heap does not give memory back and take it again in each cycle,
and the kernel does not fill each new page with zeros. After the heap
becomes smaller, the process can keep up to twice the regions in use. On a POSIX host a mapping is one private
anonymous mapping. On `wasm32-wasip3` a region is one WebAssembly page, a
mapping is one growth of the linear memory, and the memory never shrinks.
The pages of the C allocator keep the kind `OUTSIDE`.

## Generations

The heap has three generations. The nursery, generation zero, is one run of
regions that compiled code fills with a bump pointer. Gen1 is a list of
blocks of 256 KiB that only the collector fills. Gen2 is a set of segments
of 256 KiB that never move an object. A collection of the generations up to
g copies every live object of the nursery and gen1 that it covers one
generation up, and a full collection marks the live gen2 objects in place.
The policy is:

- A minor collection runs when the nursery is full. It copies the live
  nursery objects into gen1.
- When gen1 is above its maximum, the collection copies gen1 into gen2 as
  well, and the nursery survivors into fresh gen1 blocks.
- When gen2 has grown by the factor since the last full collection, or the
  `-M` limit is near, the collection is a full one: it copies the nursery
  and gen1 into gen2 and marks gen2.

A copied object keeps its new address in its old header with the low two
bits set to two. No live header has that pattern: the second bit is set only
on a blackhole, whose first bit is set as well. Heap indirections in a
copied generation are followed and not copied, and a full collection
follows a gen2 indirection and leaves it unmarked. An indirection in an
older generation stays until a collection of that generation.

### Gen2 segments

A segment is one block of 256 KiB that holds slots of one size class. The
size classes are the word counts two to eight and then four classes in each
doubling, up to 4096 words, so a slot holds at most a quarter more than its
object needs, and every object below the large object bound fits a class.
The segment header holds a bitmap with one bit for each slot. A set bit is
an occupied slot. An object copied into gen2 sets its bit when it is
allocated, so the bitmap is the free map of the allocator between full
collections. The allocator fills one segment for each size class and takes
the first free slot above its cursor.

A full collection marks in place. The header of a segment records the
epoch, the count of full collections, whose marks its bitmap holds. The
collection increments the count and clears the bitmap of a segment when it
first marks an object in it, so the start of a full collection costs
nothing for each segment. It sets the bit of each gen2 object it reaches
and queues the object for a scan: gen2 has no Cheney cursor, because its
slots are not in allocation order. While the collection traces, objects
copied into gen2 go to new segments only, because the marks of an older
segment are not final until the trace ends. A sparse gen2 is the exception.

Gen2 is sparse when its segments take 64 MiB or more, and at least 1.5 times
the bytes of its occupied slots. Before a cycle of a sparse gen2, the
collector sweeps each unswept segment. The available segments then stay
available during the cycle, with clear marks and a `reused` flag in the
header. Such a segment can hold dead objects, so it goes to the unswept list
when it is full or when the cycle ends.

The sweep is lazy. At the start of a full collection every other segment goes
to the unswept list of its class. The allocator sweeps an unswept segment of a
class when the class has no segment with room, and every collection sweeps
a bounded slice of 64 unswept segments when it ends. A sweep counts the set
bits: a segment with none, and a segment whose epoch is older than the last
full collection, goes back to the region table, a full segment waits for
the next full collection, and the others are available to the allocator.

The bytes of gen2 are the bytes of its occupied slots. A cycle counts the
bytes it marks and the slots allocated while it runs, and gen2 takes that
count when the cycle ends. A fixed block is a large object or a pinned
block. The `-F` growth rule reads this count plus the charges of the gen2
fixed blocks. The `-M` limit reads this count plus the used bytes of gen1 and
the charges of all fixed blocks.

### Gen2 cycles

Gen2 is collected by a snapshot-at-the-beginning marking that runs in
slices on the mutator thread. A cycle starts at the end of a collection
that copied gen1 into gen2, when gen2 is above its limit. The snapshot
marks the roots, scans the gen1 objects and the young pinned blocks, which
are older than the snapshot and outside the barrier, and scans the top
chunk of each stack. A full collection runs a whole cycle in one pause: it
starts a cycle, marks what it reaches while it copies, and ends the cycle.
A full collection while a cycle is active gives the cycle up and marks
again from the start.

The write barrier shades: before a store into an object the cycle marks,
the old values of its pointer fields are marked, and a store into an array
shades the element or the run it writes. A thunk update shades every
field, and it walks the static reference table of the thunk code. The
update deletes that code, and the objects the code made after the snapshot
can name the static objects of the table. The marker later finds an
indirection, which has no table. Marking follows the current fields of an object, so a value stored
after the snapshot is marked when it is old, and left to the young
collections when it is young. An object copied into gen2 while a cycle
runs is marked when it is allocated. A gen2 indirection is marked like any
object, because the marker does not rewrite the fields that name it.

Frames are write-once, and a pop deletes them without a store. The marker
scans a frame together with the frames below it in its chunk, down to the
frames an earlier scan covered, and records in the chunk the highest frame
it was scanned from. When the chain leaves the chunk, the frame below goes
on the list of pending frames of the stack, unless an earlier scan covered
it. A slice scans a pending frame, or the pop that enters its chunk does
through `aihc_stack_enter_chunk`. The list keeps every pending frame,
because a scan stops at the first chunk that the cycle scanned, and the
chunks below that chunk can still wait for a scan. A pop can pass a frame
without a read, because a forward frame gives its values to its parent.
The snapshot reached such a frame, so the cycle must keep what it names.
Thus `aihc_stack_enter_chunk` scans and removes the pending frames at or
above the frame that it enters, while their slots are intact. Then it
scans the entered frame, and a slice never scans a frame that new frames
replaced. The pending list holds live frames only.
The exception walk and
the continuation capture read frames they pop, so they scan them first
through `aihc_gc_frame_read`. A frame named by a heap object is scanned
only when it is live: at or below the stack pointer of the running stack,
or at or below the frame its thread suspended with, which
`aihc_stack_note_top` records. The copy of a young collection uses the
same rule, because a dead object in the remembered set can name a frame
that is popped. A record that gives its continuation to a thread, such as
a woken MVar or blackhole waiter, a selected thread, or a completed IO
request, sets its continuation to null. A popped frame can be under new
live frames, so the liveness rule alone does not cover such a record.

Each collection ends with a slice. The slice does the mark work the
promotions since the last slice owe, `-k` times their bytes, within a
floor of 256 KiB and a cap of 4 MiB of scanned bytes, the size of the
default nursery. A collection that copied more than the cap may mark as
much as it copied, so a gen1 collection that moves gen1 into gen2 marks
the data it added within a pause of the same order. A boxed array is
scanned in pieces of 4096 elements. The cycle ends at a slice that finds
the mark stack, the static reference tables, and the pending frames of
every stack empty. The end drops the remembered set entries of unmarked
heap objects, the stable names and the stacks of unmarked objects, frees
the unmarked gen2 blocks of the pinned list, and hands the segments to the
lazy sweep. A static object keeps its remembered set entry. When gen2
has doubled since the snapshot while a cycle is active, the next collection
is a full one: this is the degradation mode.

A cycle keeps some garbage: the promotions of the cycle, and what a dead
young object names at the snapshot. The next limit is a multiple of the kept
bytes. If a cycle keeps more than two times the live bytes of the last full
collection, and more than 128 MiB, the next cycle is a full collection.

When the collector scans an object of generation k, it copies each referent
that moves into generation k at least. Thus an old object points only at old
objects after one scan. When a referent still ends younger, because an
earlier reference copied it there, the object goes back to the remembered
set. A waiter that names a frame goes back as well while
the chunk of the frame can be scanned again: a chunk the collection scans
counts as young, and another chunk counts as its own age. The chunk is
reached only through the waiter, so the waiter must stay in the set until
the chunk is older than every collection that could scan it. The
resumption of a thread record is a root, so a record needs no such entry.

A record that deletes a pointer takes the write barrier first, so the
deletion barrier of an active cycle shades the old value. The run queue
dequeue, the pop of an MVar waiter, and the
completion of an IO request are such deletions. Without the barrier, a
thread that the snapshot reached only through the queue link of a dequeued
record is never marked, and the end of the cycle frees its record and
releases its stack.

### Write barrier and remembered set

A pointer store into an existing object outside the local nursery records the
object in the remembered set.
Compiled code reads the capability from the stack chunk header.
It loads `heap_start` and `nursery_bytes` from that capability.
The test uses an exclusive or with the aligned base and an unsigned compare against the size.
It calls `aihc_write_barrier` for every other object.
The stable base gives the correct result when the heap pointer equals the nursery end.
The sites are the array and MutVar stores and compare-and-swap
primitives in the Lir lowering, the inline thunk update in
`aihc_helpers.lir`, the array copy in `aihc_array.lir`, and every store of
a pointer into an existing object in the C runtime: thread resumption,
MVar operations, blackhole waiters, IO requests, transactions, and
`aihc_set_field`. A thunk update of an old blackhole takes the C path,
`aihc_update`, which calls `aihc_write_barrier_update`.

The remembered set is a list of objects. A store into the object that
entered last is not recorded again. A hot object still enters the list at
many stores, so the list is compacted: a sort removes the duplicates. Only
an entry from `aihc_remember` can repeat an object. The update barrier adds
a blackhole, which is updated once, and a collection adds each object that
it keeps once. Those entries do not count. The list is compacted when it is
full and at least half of it is entries that can repeat, and before a
collection scans it when it has such an entry. Without this rule, a program
that updates many old thunks sorted the whole list again each time it was
full. A collection scans each entry with the generation of the entry
as the floor of its referents and then drops the entry. An entry in a
copied generation is dropped unscanned: the object is copied and scanned if
it is live. A static entry is dropped unscanned in a full collection, which
traces static objects through the reference tables alone, so an evaluated
CAF that no live code reaches gives its value up.

A large boxed array has a card table: one byte for each run of 128
elements, behind the array in its region run. A store through `writeArray#`,
`writeSmallArray#`, or the compare-and-swap primitives calls
`aihc_write_barrier_at` with the index of the element, and the array copy
calls `aihc_write_barrier_range` with the run it writes. The barrier sets
the cards of the run and records the array. A collection that scans the
array from the remembered set scans only its dirty cards. A card becomes
clean when every referent of its run is in the generation of the array or
above, and the array leaves the remembered set when every card is clean. A
collection that reaches the array as a new object scans every card. The
barrier without an index sets every card of a large array.

### Objects that never move

A large object and a pinned block keep their generation and the mark of the
running collection in the second slot of their pinned block header: the low
56 bits are the charge, bits 56 to 59 the generation, and bit 63 the mark.
A collection of the generations up to g frees every unmarked block of
generation g or below. A marked block takes the generation of its first
referrer, as a copied object does. A small pinned block is a C allocation
outside every region. The collector tells it from a static object by its
kind: the runtime allocates pinned only byte arrays and IO requests, and no
static object has either kind.

Each capability keeps its young fixed blocks on its own list, and the
machine keeps the gen2 fixed blocks on one list. A collection sweeps the
young lists of the capabilities that it collects. Only a full collection
sweeps the gen2 list. Thus the sweep of a local collection does not walk
the gen2 blocks or the blocks of another capability. A block that a
collection or a promotion moves into gen2 goes to the gen2 list at the next
sweep of its young list. The sweep at the end of a gen2 cycle walks every
list, because a young list can hold such a block until then.

A fixed block is a large object or a pinned block. The machine keeps the
charges of the fixed blocks of each generation in `fixed_generation_bytes`.
A new fixed block counts in generation zero. A promotion moves the charge of
a fixed block to its new generation. The sweep removes the charge of each
fixed block that it frees. A gen1 fixed block goes into gen2 with the rest of
gen1 when the `-B` count ends. The gen2 limit test and the doubling test of a
cycle add the charges of the gen2 fixed blocks to the gen2 bytes. The next gen2 limit after a cycle also
includes these charges. Thus a dead old fixed block causes a collection
before the `-M` limit is near.

A static object is older than every generation. A full collection marks
the static objects it reaches in an address set and scans each one once.

### Stack chunk ages

A continuation frame is write-once, so a stack chunk carries one age for
its frames. A collection of the generations up to g scans the frames it
reaches in chunks of generation g or below. When the collection ends, each
chunk with a scanned frame takes generation g plus one, or the youngest
generation its frames refer to when that is lower, so a collection of that
generation scans the chunk again. The chunk of the running stack pointer
stays young, because compiled code pushes into it without a runtime call.
The walk of a collection stops at the first chunk older than the collected
generations, so no chunk may be younger than a chunk above it: when a chunk
takes a low age, the chunks above it take that age as well.

A chunk becomes young again when the stack pointer enters it from above.
The continue helpers and the inline returns of compiled code compare the
stack limit of the entered frame with the previous one. On a change, a
continue helper calls `aihc_stack_enter_chunk`. A resumed
thread makes the chunk of its continuation young in `aihc_lir_take_resume`,
and a new or reused chunk starts young.

Stack chunks come from `STACK` regions. A released chunk goes to the spare
list of the machine and is used again. Stack regions are not in the heap
statistics or in the `-M` limit.

## Runtime statistics

Set the environment variable `AIHC_RTS_STATS` to a file path to get the
runtime statistics of a program. When the program exits normally, the runtime
writes one JSON object to that file:

```json
{"schema": 8, "peak_heap_bytes": 0, "allocated_bytes": 0, "gc_count": 0, "gc_time_ns": 0, "gc_max_pause_ns": 0, "live_bytes": 0, "gc_minor_count": 0, "gc_gen1_count": 0, "gc_full_count": 0, "escape_count": 0, "push_count": 0, "gc_nursery_count": 0, "gc_barrier_count": 0, "gc_large_count": 0, "gc_escape_count": 0, "gc_push_count": 0, "gc_heap_limit_count": 0, "gc_request_count": 0, "gc_gen2_limit_count": 0, "gc_soft_limit_count": 0, "gc_copied_gen1_bytes": 0, "gc_copied_gen2_bytes": 0, "gc_minor_time_ns": 0, "gc_gen1_time_ns": 0, "gc_full_time_ns": 0, "gc_mark_time_ns": 0, "gc_sweep_time_ns": 0, "gc_marked_bytes": 0, "gc_swept_free_bytes": 0, "stm_commit_count": 0, "stm_wait_count": 0, "stm_wake_count": 0, "spark_created_count": 0, "spark_dud_count": 0, "spark_overflowed_count": 0, "spark_converted_count": 0, "spark_collected_count": 0, "spark_fizzled_count": 0, "spark_shared_count": 0, "max_live_bytes": 0, "resident_max_bytes": 0, "mapped_bytes": 0, "mapped_max_bytes": 0, "free_max_bytes": 0, "nursery_max_bytes": 0, "gen1_max_bytes": 0, "gen2_max_bytes": 0, "large_max_bytes": 0, "pinned_max_bytes": 0, "stack_max_bytes": 0, "compact_max_bytes": 0, "pinned_c_bytes": 0, "pinned_c_max_bytes": 0, "gen2_peak_segment_bytes": 0, "gen2_peak_slot_bytes": 0, "collector": {}}
```

A normal exit is a return from `main` or an `exitWith` call. A runtime failure
writes no file. An empty value counts as an unset variable.

- `peak_heap_bytes` is the largest occupied count. The runtime samples it
  at the start of each collection and at exit. The occupied count adds the
  used part of each nursery, the used part of gen1 at the last collection
  of each capability, the occupied gen2 slots, and the pinned blocks and
  large objects. The occupied gen2 slots are the slots that the last gen2
  cycle marked and every slot that a collection took after it, also the
  slots of objects that are dead now. Thus this count is not the live
  data, and it is not the resident memory. It does not count the free
  regions, the unused part of a segment or a slot, the dead slots that the
  lazy sweep did not reach, or the stacks. Use the memory accounts below
  for the resident memory.
- `allocated_bytes` counts actual movable allocations and complete pinned block charges of all capabilities.
  Unused reservations and collector copies do not increase this count.
  Host buffers use the same count and heap budget.
- `gc_count` is the number of collections.
- `gc_time_ns` is the monotonic time the collections took, in nanoseconds.
- `gc_max_pause_ns` is the monotonic time of the longest collection, in nanoseconds.
  It does not include the stop after a concurrent local collection, which starts a gen2 cycle or marks a slice.
  The collector profile gives that stop.
- `live_bytes` is the occupied count (see `peak_heap_bytes`) directly
  after the last collection. It counts the objects of the old generations
  and the pinned blocks. Before the next gen2 cycle ends, it also counts
  the dead objects that went into gen2.
- `gc_minor_count`, `gc_gen1_count`, and `gc_full_count` count the
  collections that copied the nursery alone, the nursery and gen1, and
  every generation.
- `escape_count` counts the stores that gave an object outside the local
  heap a value of the local heap. The local heap of a capability is its
  nursery and its gen1. The count covers the compiled store sites into
  references and boxed arrays, the update of a thunk, `MVar` puts, `TVar`
  writes, and `aihc_set_field`. In the end state of
  [multi-threaded-rts-design.md](multi-threaded-rts-design.md) each such
  store promotes its value. The count adds the stores of all capabilities.
- `push_count` counts the threads that a capability pushed to an idle
  capability.
- The seven `gc_*_count` fields from `gc_nursery_count` to
  `gc_request_count` divide `gc_count` by the reason that started each
  collection. `gc_nursery_count` counts a reservation that found no room
  in the nursery. `gc_barrier_count` counts barrier work that reached the
  `-R` budget. `gc_large_count` counts fixed allocations that reached the
  nursery size. `gc_escape_count` counts a promotion that reached an
  object that a copy cannot promote. `gc_push_count` counts a push of
  threads to an idle capability. `gc_heap_limit_count` counts a full
  collection for the `-M` limit. `gc_request_count` counts a request of
  the program, of the runtime start, or of the snapshot of a gen2 cycle.
- `gc_gen2_limit_count` counts the collections that copied gen1 only
  because gen2 was above its limit.
- `gc_soft_limit_count` counts the gen1 copies and the gen2 cycles that
  started early because the process was at its soft memory limit. See "Soft
  memory limit" in `gc-design.md`.
- `gc_copied_gen1_bytes` and `gc_copied_gen2_bytes` count the bytes that
  the collector copied into gen1 and into gen2. The gen2 count also holds
  the copies of a promotion. A pinned block that moves into gen2 in place
  is not a copy.
- `gc_minor_time_ns`, `gc_gen1_time_ns`, and `gc_full_time_ns` divide
  `gc_time_ns` by the oldest generation that each collection copied. The
  mark and sweep slices of a gen2 cycle go to the time of the collection
  that runs them.
- `gc_mark_time_ns` and `gc_sweep_time_ns` are the time of the gen2 mark
  slices and of the gen2 sweep slices. The mark time includes the end of
  each gen2 cycle. A slice runs in a collection, so its time is also in
  the kind time of that collection. Most gen2 cycles run as slices in gen1
  collections, so `gc_gen1_time_ns` minus these two times is the cost of
  the copy into gen1.
- `gc_marked_bytes` adds the gen2 bytes that each finished gen2 cycle
  marked. The marked bytes include the objects that went into gen2 while
  the cycle marked, because these objects are live by construction.
- `gc_swept_free_bytes` adds the gen2 slot bytes that the sweep freed.
  Pinned blocks and large objects are not in this count.
- `stm_commit_count` counts the STM commits with writes and the expiries of
  `registerDelay` timers.
- `stm_wait_count` counts the waits of transactions in `retry`.
- `stm_wake_count` counts the waits that a commit, the end of a `safe`
  call, or a deadlock ended. A commit ends only the waits of transactions that read a
  variable that it wrote, so this count is less than `stm_wait_count` times
  the commits.
- The seven `spark_*_count` fields count the sparks, with the words of GHC.
  `spark_created_count` counts the sparks that went into a pool.
  `spark_dud_count` counts the calls of `spark#` with a value, and
  `spark_overflowed_count` counts the calls with a full pool. These calls
  make no spark. `spark_converted_count` counts the sparks that a spark thread
  evaluated. `spark_fizzled_count` counts the sparks that another thread
  evaluated first, and `spark_collected_count` counts the sparks that no other
  object named. `spark_shared_count` counts the sparks that a capability gave
  to the other capabilities. With one capability, each field is zero. See
  "Sparks" in [multi-threaded-rts-design.md](multi-threaded-rts-design.md).
- The runtime counts the copy and time values for each capability, and it
  adds them when the program stops.
- `max_live_bytes` is the largest `live_bytes` after a collection. GHC.Stats
  gives the same value.
- The fields from `resident_max_bytes` to `gen2_peak_slot_bytes` are the
  memory accounts. Refer to "Memory accounts" below.
- `collector` is the collector profile. Refer to "Collector profile" below.

### Collector profile

The member `collector` of the statistics file is one JSON object.
It gives the pauses of the collector and the counts of the heap.
The runtime keeps one profile for each capability, and the file gives the sum.

A histogram is an object with three members.
`max` is the largest value, and `sum` is the sum of the values.
`log2` is an array of counts.
Entry zero counts the value zero.
Entry `k` counts each value `v` with `2^(k-1) <= v < 2^k`.
The array ends at the last entry that is not zero.
For a time in nanoseconds, entry 20 is about one millisecond, and entry 30 is about one second.

These histograms give the pauses:

| Member | One value for each | Value |
| --- | --- | --- |
| `minor_ns`, `gen1_ns`, `full_ns` | Collection, by the oldest generation that it copied | The time of the collection. `gc_time_ns` is the sum. |
| `mutator_pause_ns` | Collection request of a capability | The time that the mutator of that capability lost: the waits for the stop and the locks, the collections, and the gen2 steps after them |
| `stop_ns` | Stop of the machine | The time from the request to the end of the stop |
| `stop_wait_ns` | Stop of the machine | The time from the request until every other running capability parked |
| `park_ns` | Capability that parked for a stop | The time that it parked |

`gc_max_pause_ns` does not include the stop that starts a gen2 cycle or marks a slice after a local collection.
`mutator_pause_ns` includes that stop for the capability that leads it.
`park_ns` includes it for each other capability.
A machine with one capability has no stops, so the three stop histograms are empty.

The member `stops` gives the stops by their cause.
It has one object for each cause:

| Cause | Stop |
| --- | --- |
| `gen2_step` | The gen2 steps after a local collection without a stop: the start of a cycle and the mark slices |
| `full` | A collection of every generation |
| `collection` | Each other collection that stops the machine |
| `nursery` | A growth of the nursery arena |
| `sweep` | The sweep of all of gen2 after a full collection that the program asked for |

Each object has the histogram `stop_ns` and the sum of the time of each phase:

| Member | Phase |
| --- | --- |
| `wait_ns` | The time from the request until every other running capability parked |
| `copy_ns` | A collection, without its gen2 steps |
| `cycle_start_ns` | The start of a gen2 cycle |
| `mark_ns` | The mark slices, without the end of the cycle |
| `cycle_finish_ns` | The end of a gen2 cycle |
| `sweep_ns` | The sweep of gen2 segments |

The sum of `stop_ns` minus the sum of the phases is the time of the locks and of the other work of the leader.

These members give the survivors:

- `survivor_bytes` is a histogram of the bytes that each collection copied.
- `nursery_survivor_bytes` is the sum of the copied bytes whose original was in a nursery.
  Divide it by `allocated_bytes` to get the part of the allocation that survives one collection.
- `gen1_survivor_bytes` is the sum of the copied bytes whose original was in gen1.
- `gen1_collected_bytes` is the sum of the bytes of gen1 before each collection that copied it.
  Divide `gen1_survivor_bytes` by it to get the part of gen1 that survives.

These members give the escapes.
They stay zero with one capability.

- `promotion_bytes` is a histogram of the bytes that each promotion by a copy moved into gen2.
  A promotion whose value has a copy already has the value zero.
- `promotion_nursery_bytes` and `promotion_gen1_bytes` are the sums of these bytes.
  The first is for originals in the nursery of the capability.
  The second is for originals in the other parts of its local heap.
- `promotion_blocked_count` counts the promotions that needed an escape collection.
- `escape_collection_bytes` is a histogram of the bytes that each escape collection moved into gen2 for its escape values.
- `push_collection_bytes` is the same histogram for the threads that a push moves.
- `push_copy_bytes` is a histogram of the bytes that each promotion of a pushed thread by a copy moved into gen2.
  Such a thread needs no collection.
- `push_copy_blocked_count` counts the pushed threads whose promotion by a copy stopped.
  A collection then moved their young graphs.

These members count the cold path of the write barrier.
The object of the store is not in a nursery.

- `update_gen1_count` and `update_old_count` count the updates of a thunk in gen1, and of an older thunk.
- `store_gen1_count` and `store_old_count` count each other pointer store into an object in gen1, and into an older object.
  A copy into an array counts one time.
  The stores of the runtime into its records are in these counts.

Divide these counts by `allocated_bytes` to get the rate of stores into old objects.

These members give the garbage that a gen2 cycle keeps.
An incremental cycle is a cycle that ended without a collection of every generation.

- `cycle_count` counts the incremental cycles.
- `cycle_start_bytes` is the sum of the bytes of gen2 at the snapshot of each such cycle.
- `cycle_promoted_bytes` is the sum of the bytes that collections and promotions copied into gen2 while each such cycle marked.
  The cycle keeps all of these bytes.
- `cycle_kept_bytes` is the sum of the bytes of gen2 at the end of each such cycle.
- `exact_count` counts the collections of every generation that came directly after an incremental cycle.
- `exact_before_bytes` is the sum of the bytes that the cycle before each such collection kept.
- `exact_live_bytes` is the sum of the bytes that each such collection found live.
  The difference from `exact_before_bytes` is garbage that the cycles kept, less the change of the live data between the two.

These members count the collections of every generation by their cause:

- `full_inflated_count`: the last cycle kept more than two times the bytes of the last such collection. A machine with workers has no such collection.
- `full_degraded_count`: gen2 doubled while a cycle marked.
- `full_limit_count`: the `-M` limit.
- `full_other_count`: a request of the program, a heap profile, or the runtime.

### Memory accounts

The memory accounts tell where the memory of the process is. The region
table counts its regions in groups of kinds:

| Group | Region kinds | Content |
| --- | --- | --- |
| `nursery` | `NURSERY` | The nurseries of all capabilities |
| `gen1` | `GEN1`, `FROM1` | The blocks of gen1 |
| `gen2` | `GEN2` | The gen2 segments |
| `large` | `LARGE` | Large objects |
| `pinned` | `PINNED` | Large pinned byte arrays and host buffers |
| `stack` | `STACK` | Stack chunks |
| `compact` | `COMPACT`, `COMPACT_IMPORT` | Compact regions |
| `free` | `FREE` | Free regions that the table keeps for reuse |

A group count changes when a run of regions changes its kind: an acquire,
a release, and a change of the kind. The table also counts the regions of
the host mappings that it did not give back. A free region is in this
count, but its pages are resident only after the runtime wrote them. The
counts are always kept, and their cost is a few atomic additions for each
run. A read walks nothing. A count is a multiple of 64 KiB.

The statistics file gives these accounts:

- `resident_max_bytes` is the largest resident memory of the process, from
  the host: `resident_size_max` of the task on Darwin, `VmHWM` on Linux,
  and the size of the linear memory on `wasm32-wasip3`. It also counts the
  memory of the C allocator, the stacks of the OS threads, and the image
  of the program.
- `mapped_bytes` is the bytes of the host mappings at exit, and
  `mapped_max_bytes` is their largest value.
- `nursery_max_bytes` to `compact_max_bytes` and `free_max_bytes` are the
  largest bytes of each group. Each group has its own maximum, so the
  maxima can come at different times, and their sum can be more than
  `mapped_max_bytes`.
- `pinned_c_bytes` and `pinned_c_max_bytes` are the bytes of the C
  allocations of small pinned blocks at exit, and their largest value.
  A small pinned block is outside the region table. The pool of small
  blocks never frees its memory, so the count includes the free blocks of
  the pool.
- `gen2_peak_segment_bytes` is the largest bytes of the gen2 segments at
  the end of a collection. `gen2_peak_slot_bytes` is the bytes of the
  occupied gen2 slots at the same time: the slots that the last gen2 cycle
  marked and the slots that the collections took after it. The ratio of
  the two values is the fragmentation of gen2: the free slots of the
  segments, the rest of each segment, and the dead slots of the segments
  that the lazy sweep has not reached.

The option `-om<file>` writes the memory log. The end of each gen2 cycle
writes one line, and the exit writes one more line. The first line names
the columns, and a tab separates two columns, so a plot program reads the
file as it is. The runtime writes each line to the file at once, so the
log of a long run is available while the program runs. The columns are:

| Column | Value |
| --- | --- |
| `seconds` | The time since the runtime read the option |
| `event` | `cycle` at the end of a gen2 cycle, or `exit` |
| `full_gc_count` | The finished gen2 cycles |
| `resident_bytes` | The resident memory of the process, from the host |
| `mapped_bytes` | The bytes of the host mappings |
| `nursery_bytes` to `free_bytes` | The bytes of each group now |
| `pinned_c_bytes` | The C allocations of small pinned blocks |
| `gen2_slot_bytes` | The occupied gen2 slots, as for `gen2_peak_slot_bytes` |
| `live_bytes` | The bytes that the last collection kept |

The groups always add up to `mapped_bytes`. A line costs one read of the
resident memory from the host. The log costs nothing between two cycles.
The `wasm32-wasip3` host has no memory log. The option `-om` stops a
program there.

### Allocation profile

`aihc build --profile-allocations` makes a build that counts the heap
objects the program allocates. Each unit gets the counters, the
dependencies too, at the optimization level of the build. The
statistics object then has one more field, `allocations`: one entry for each
info table that allocated, the most bytes first.

```json
"allocations": [
  {"name": "C aihc-prim-0.13.0:GHC.Types::", "objects": 3614166, "bytes": 86739984},
  {"name": "F exe:Main:$main_argument_thunk", "objects": 2891008, "bytes": 69384192}
]
```

- The first letter of a name gives the kind of object: `C` a constructor, `F`
  a thunk, and `P` a closure or a partial application. The rest is the
  package, the module, and the name of the constructor or the function. A
  partial application also shows the number of argument groups it waits for.
- The counts are the objects that the generated code allocates. Objects that
  the runtime allocates, such as byte arrays, buffers, and the partial
  applications of the apply helpers and of `aihc_apply_slow`, are not in the
  list, so the sum of the list can be less than `allocated_bytes`.
  Continuation frames live on thread stacks, so they are not in the list
  either.
- The counters cost a load, an add, a store, and a compare for each count
  at each allocation, so a profiled program runs more slowly. Only measure
  the counts of such a program, not its time.
- The counters are not atomic. With more than one capability, two
  capabilities can lose a count of each other, so the counts are a lower
  bound. Use `+RTS -N1` for exact counts.

The lowering keeps two counters for each info table (the objects and the
words) in the internal data `aihc_allocation_profile_counts` of each unit,
with the names in `aihc_allocation_profile_names`. The internal table
`aihc_allocation_profile_table` of the unit holds their number and the
addresses of both (`AihcAllocationTable` in `aihc_runtime.h`). When a
counter of the unit counts its first object, the code calls
`aihc_allocation_profile_register` with the table, and the runtime adds it
to its list. `aihc_runtime_statistics_report` adds up the entries of all
tables by name and writes them.

### Ticky counters

`aihc build --ticky` makes a build that counts the entries of each function.
Each unit gets the counters, the dependencies too, and the store keeps the
ticky units apart from the normal units. At exit, the program writes the
counts to the file that `AIHC_TICKY` names. Without the variable, the file is
the program name with `.ticky.json` added, in the current directory.

```json
{"version": 1, "rows": 4, "functions": [
  {"name": "exe:Main:$step", "entries": 1000000},
  {"name": "exe:Main:$step_cont", "entries": 500000}]}
```

`rows` is the number of counter rows: the capability count. The list holds
each function with one or more entries, the most entries first. A name is
the GRIN function name, with `:` between the package, the module, and the
name. CPS conversion makes a function for each continuation, so one Haskell
binding can have more than one entry.

- The counts are exact, also with more than one capability. Each capability
  writes its own counter row, and the report adds up the rows.
- A count costs three loads, a multiply, and a load, an add, and a store at
  each function entry. A program with many small functions runs about two
  times the instructions. Only measure the counts of such a program, not its
  time.
- `Grin.mergeIdenticalFunctions` keeps one of two identical functions. They
  then have one counter.
- Only the POSIX hosts write the report. `aihc build` refuses the flag for
  `wasm32-wasip3`.

The lowering keeps a table for each unit, `aihc_ticky_table`
(`AihcTickyTable` in `aihc_runtime.h`): the number of counters, the bytes of
one counter row, the name of each counter, and the fields that the runtime
writes. At the entry of a function, after the stack allocations, the code
loads the rows from the table. If the table has no rows, a cold block calls
`aihc_ticky_register`. The registration allocates one row for each
capability, each row on its own 128-byte line, and adds the table to its
list. Then the code adds one to the counter of the function in the row of the
capability. It finds the row with the `index` field of the capability, at ten
pointer words plus 16 bytes.

A failed heap check before the first effect of a function runs the function
again from its entry after the collection. The cold block of that heap check
subtracts one from the entry counter first. The thread can then continue on a
different capability, so one row can go below zero, but the sum of the rows
stays exact.

`aihc_runtime_statistics_report` calls `aihc_ticky_report` (in
`aihc_ticky.c`), also without `AIHC_RTS_STATS`. The design of the counters
that come next is in `docs/design/ticky-counters.md`.
### Cost-centre profile

`aihc build --profile` gives each function of each unit a late cost centre,
as GHC does with `-fprof-late`. The lowering adds the cost centres after the
optimization of the unit, so the profiled program runs the optimized code.
Each unit holds its own cost centres, so the flag does not imply `--lto`.
At exit, the program writes a report in the format of a GHC `.prof` file to
the file that `AIHC_PROFILE` names. Without the variable, the file is the
program name with `.prof` added, in the current directory. The program also
writes the time samples as folded stacks to the same name with `.folded` in
place of `.prof`. Each line of that file is one stack and its sample count.
Give the file to `inferno-flamegraph`, `flamegraph.pl`, or speedscope to get
a flame graph:

```bash
nix shell nixpkgs#inferno -c inferno-flamegraph < main.folded > main.svg
```

```text
COST CENTRE       MODULE   PACKAGE   no.  ticks    bytes  %time %alloc  %time %alloc

MAIN              MAIN     <built-in>  0      0        0    0.0    0.0  100.0  100.0
 main             Main     exe         1      2        0    0.4    0.0  100.0  100.0
  build           Main     exe         2    498   458752   99.6  100.0   99.6  100.0
```

- The first table gives each cost centre with 1% or more of the time or of
  the allocation, over all its stacks.
- The second table gives each cost-centre stack, one line for each, with
  one space of indent for each level. The individual columns are the costs
  of the stack itself. The inherited columns include the stacks above it.
- A cost centre is a GRIN function. A continuation counts as the function
  that it continues. A thunk and a closure have the cost centres of their
  own functions, such as `main_argument_thunk`.
- The stack of a sample is the chain of continuation frames: the function
  that a frame returns to is the caller. A tail call leaves no frame, so the
  function that makes a tail call is not in the stack of the function that
  it calls. An update frame gives the cost centre of its thunk.
- A cost centre that is already in a stack does not go on the stack again.
  The stack goes back to that cost centre, as in GHC. Thus a recursion does
  not make a deeper stack.
- `[collection]` is a sample in a collection, above the stack that started
  it. `[runtime]` is a sample before the first function starts.
  `[truncated]` is the bottom of a stack of more than 65536 frames.
- A tick is one interval of CPU time. `AIHC_PROFILE_INTERVAL_US` sets the
  interval in microseconds. The default is 1000. The report gives the sum of
  the CPU time of all threads that run a capability.
- On Linux, an `ITIMER_PROF` timer sends `SIGPROF`. The kernel examines
  the timer only at its own clock tick. With `CONFIG_HZ=250`, it sends at
  most one signal each 4 ms, and a test gave 505 signals for 2 s of CPU
  time. Thus each signal reads the CPU time of its thread
  (`CLOCK_THREAD_CPUTIME_ID`), and adds the full intervals since the last
  signal of the thread to its pending ticks. Before, each signal was one
  tick, and a report gave approximately a quarter of the CPU time.
  On macOS, a sampler thread sends `SIGPROF` to each thread of the program
  that used an interval of CPU time. macOS examines an `ITIMER_PROF` timer
  only when the thread goes into the kernel. Thus that timer put too many
  samples in collections, because a collection goes into the kernel at each
  page fault.
- The sampler thread often wakes much later than the interval, and a
  pending signal does not go to a thread a second time. Thus one signal can
  stand for more than one interval. Before it sends the signal, the sampler
  adds the full intervals of the thread to the pending ticks of the thread.
  A time sample takes all the pending ticks. Before this, a signal was only
  one tick, and a report gave approximately a third of the CPU time.
- The allocation is sampled. A refill of the nursery takes a sample when the
  capability allocated `AIHC_PROFILE_ALLOCATION_BYTES` (default 262144) since
  its last sample, and the sample gives all those bytes to its stack. A
  refill comes at each nursery block (`-n`, 32 KiB by default), so a sample
  holds at least one block. Objects that the runtime allocates outside the
  nursery, such as large byte arrays, are not in the samples.
- Two functions that `mergeIdenticalFunctions` makes into one have one cost
  centre.

At its entry, each function stores its continuation in the capability field
`profile_frame`, then the address of its cost-centre descriptor in
`profile_code`. A function without a continuation stores only the
descriptor. Each entry thus costs one or two stores. Tail-call groups and
the copies of continuations stay as in an optimized build, because each
member keeps its own stores. The descriptor (`AihcCostCentre` in
`aihc_runtime_internal.h`) holds a magic word, then the name, the module,
and the package of the function. The info table of each function object of
the unit has the address of the descriptor of its function after the byte
fields, where a table with a next stage has that stage.

A time sample and an allocation sample walk the frames from `profile_frame`
through field zero of each frame. The walk reads a frame only when the region
table gives a stack chunk for its address. It reads an info table and a
descriptor only when the readable segments of the executable hold them, and
it uses a descriptor only when its first word is the magic word. Thus a stale
continuation stops the walk and does not cause a fault.

Each OS thread adds its samples to its own tree of cost-centre stacks, so
two capabilities do not write the same memory. A tree has a hash table of
the children of each node. When a time signal interrupts an allocation
sample of the same thread, the signal does not walk the stack. Its ticks stay
pending, and the allocation sample gives them to the stack that it walks.
At exit, the profiler adds the trees into one tree and writes the files.

The cost of a sample does not increase with the square of the depth of its
stack:

- Each tree has a position table: a hash table from a cost centre to its
  position in the stack of the current sample. A cost centre that is
  already in the stack thus takes one lookup, not a search of the
  ancestors of the node.
- Each tree has a cache of info tables. The cache gives the cost centre of
  a frame without a search of the segments of the executable.

A tree holds at most `AIHC_PROFILE_STACKS` stacks (default 1048576). When a
sample has a stack that a full tree cannot hold, the sample gives its costs
to the deepest stack of its path that is in the tree. Thus the totals and
the inherited costs stay correct, but the individual costs of that stack
include costs of stacks above it. The `incomplete` line of the header gives
these samples and their ticks and bytes. Before, the profiler dropped such
a sample with its ticks. An optimization of the compiler with `-O2` filled
the tree early, and the report lost about 97% of the time. The
`unassigned` line gives the ticks of a thread that does not run a
capability. The total time does not include them.

Each tree also has a flat table: the costs of each running cost centre.
A sample adds its costs to the cost centre of the running function, also
when its stack is incomplete. The first table of the report comes from the
flat tables. Thus that table stays correct when a tree is full. A flat
table holds 131072 cost centres. When a flat table is full, the first table
comes from the stacks of the tree, as before.

Only the POSIX hosts have the profiler. `aihc build` refuses the flag for
`wasm32-wasip3`.

The environment parser lives in `aihc_runtime_options.lir` next to the RTS
option parser. The POSIX host flattens `environ` into one buffer of
`NAME=VALUE` strings, and the C runtime reads the path through
`aihc_rts_stats_path`.

The `wasm32-wasip3` target does not implement the hook yet. The P3 driver
reads no environment, every file write on that host is one asynchronous
stream that the driver pumps. A
`wasm32-wasip3` program therefore never writes the file, even when the
runner passes `--env AIHC_RTS_STATS=<path>` and `--dir` to wasmtime.

STM delay variables use `wasi:clocks/monotonic-clock@0.3.0` on this target.
The runtime submits a timer request for the earliest deadline of the delay variables that the transaction read.
`awaitIO#` preserves the continuation while `wait-until` waits on the host.
The event of the WASI request completes it and resumes the continuation.
The runtime then updates expired delay variables before the transaction starts again.
Timer variables remain garbage collection roots throughout the wait.

Native heap objects have an eight-byte header followed by payload slots.
The header contains an info-table address and two low tag bits.
A program with enumerated eval and apply has a tag word in place of the address.
Info tables have eight-byte alignment on every target.
In a thunk, bit zero alone marks a claimed or an evaluated thunk.
Both bits mark a claim between its two stores, which one capability never shows.
Header readers mask both bits before they read the info table.

The first word of a stack frame is not such a header.
On `linux-amd64`, `linux-arm64`, and `apple-arm64`, it is the address of the code of the frame.
On the other targets, it is the address of the info table.
One bit of the word marks a frame that a pause processed.
Refer to "Stack frames" in [lir.md](lir.md).

### Tag words

A program with enumerated eval and apply knows each constructor, closure, and thunk that its code makes.
The header of these objects is a tag word, and not the address of an info table.
The tag word holds the facts that the collector and compiled code read most.
Thus the collector copies and scans most objects, and a dispatch function selects its alternative, without a load from an info table.
The object does not become larger.

| Bits | Contents |
| --- | --- |
| 0 and 1 | The state of a thunk, as in each other header |
| 2 | One. This bit is zero in the address of an info table |
| 3 | One if the info table has a static reference table |
| 4 and 5 | The object kind: saturated constructor, closure, thunk, or partial constructor |
| 6 to 14 | The shape: one bit for each field, which is one for a pointer, and then one more bit |
| From 15 | The number of the info table |

The position of the highest bit of the shape is the number of fields.
A partial constructor and an object with more than eight fields have the shape zero.
The collector reads the info table of such an object.

The program defines the array `aihc_program_infos`.
The first word of the array is the largest number, and the table of number `n` is at index `n`.
The low three bits of the number of a saturated constructor are the pointer tag of the constructor.
Thus the numbers of the constructors have gaps, and the array has a null pointer in each gap.
A case with the pointer tag seven selects its alternative with the other bits of the number.

A program with fewer than 65536 numbers has tag words of 31 bits.
Compiled code stores such a word with one instruction, and it needs no relocation.
The `backend_entry` field of the info table holds the tag word, because no code enters the object through its table.
The application of a closure takes the header of the next stage from this field.

These headers stay addresses of info tables:

- The header of a stack frame.
- The header of an indirection, an array, a thread record, and each other runtime object.
- Each header of a program without enumerated eval and apply. Its array is empty.

### Pointer tags

A pointer to a heap object can carry a pointer tag in its low three bits.
Every object is word aligned, so the bits are free.
The native `linux-amd64` and `linux-arm64` targets (ELF objects) and the native `apple-arm64` target (Mach-O objects) give tags.
The wasm32 target does not.
The field `lowerPointerTags` of the Lir target is the switch.
On each other target, every pointer has tag zero.

A target with tags obeys this rule: each pointer to an object of the first four rows always has the tag of its row.

| Object | Tag |
| --- | --- |
| Saturated constructor with an index of zero to five | The index plus one |
| Saturated constructor with a larger index | Seven |
| Function closure with a remaining arity of one to six | The arity |
| Partial application of a constructor, and a function closure with a larger arity | Seven |
| Thunk, indirection, blackhole, frame, and runtime object | Zero |

A function closure always wants one argument group or more.
The lowering refuses a closure that wants none, and the collector verifier stops on one.

Thus code can read a field of a known constructor at a constant offset that includes the tag.
A pointer with a tag is a value, and the evaluated check reads no memory.
A tag of seven says that the reader must read the header.
A pointer with tag zero can also be a value: a mutable variable or an array is a runtime object.
Thus the slow path of the evaluated check reads the header and accepts each value.

The code that makes an object also makes the pointer with the tag.
No other code calculates a tag, with one exception: an application that makes a new stage of an object takes the tag from the new info table.
The fast path is `applyPartial` and `@aihc_lir_apply_partial`, and the slow path is `aihc_copy_with_fields`.
A temporary root of the runtime also has its tag.
An evaluation returns the pointer that the code of the thunk returns.
An update stores the same pointer in field zero of the thunk.
A primitive operation returns the pointer that a store put in the mutable object.

On `linux-amd64` and `linux-arm64`, the symbol of a static object is the address of the object plus the tag.
Thus code of another module needs no data about the object.
A static thunk has tag zero, so its symbol is its address.

A Mach-O linker divides a section at the addresses of its symbols.
The Apple linker `ld64` writes the parts one after the other.
If a symbol is in a word with a relocation, the bytes of the second part replace a part of the address in that word.
Thus, on `apple-arm64`, one pad word is before the header of each static object, also of a static thunk.
The symbol of the object is the address of the pad plus the tag.
Each use of the symbol adds eight, thus the pointer is the address of the object plus the tag.
The field `lowerStaticPad` of the Lir target is the size of the pad. It is zero on the other targets.
The native loader of the repl and of the splices also adds this number.
A Mach-O object also has a private symbol at the start of the pad of each static object with a tag.
The symbol with the tag has the `N_ALT_ENTRY` flag, so the linker keeps the object in one part.
The Mach-O writer refuses an object that has a tagged symbol in a word with a relocation.

Two pointers to one object always have the same tag, so a compare of two pointers needs no mask.

A missed tag can give a wrong result with no crash.
Thus the collector verifier compares the tag of each reachable pointer with the info table of its object.
The GRIN `gc-stress` fixtures run this check on a target with tags.
A runtime record with the kind of a node, such as a prompt tag, has the constructor index 65535, and its tag is zero.

The collector preserves the low three bits of each pointer field, root, remembered-set entry, and resume record it moves.
It masks the tag before it reads an object, looks up a region, or compares an address.
When the collector shortcuts an evaluated thunk or an indirection to its value, the result takes the tag of the value field it read.
A frame, an info table, and a record of the C runtime are never tagged.

`anyToAddr#` gives the pointer with its tag, and `addrToAny#` takes that pointer back.
Thus the address of a value is not always the address of its header.

Obey these rules when you change the lowering or the runtime:

- Make a pointer to a new object with `nodePointerTag` and `tagPointer`, or with `aihc_info_tag` in C.
- Remove the tag before you read the header of an object whose constructor or arity you do not know.
  Use `pointerAddress` in the lowering, `@aihc_pointer_address` in a `.lir` file, and `aihc_untag` in C.
- Test for tag zero before you read the header of the result of an evaluation.
- Do not use tag seven as an index or as an arity. It has more than one meaning.
  The inline application uses the tag only for an arity below seven.
- Give two alternatives of one case different constructor indices. The lowering refuses equal indices.
- If you change the table of tags, change these places together: `constructorPointerTag`, `closurePointerTag`, and `applyPartial` in the lowering, `@aihc_lir_apply_partial` in `aihc_helpers.lir`, and `aihc_info_tag` in C.
- After a change, run the `gc-stress` fixtures and a program with `AIHC_GC_VERIFY`.
- If a build has a fixed `AIHC_COMPILER_IDENTITY`, use a new store after a change of the tags.
The C runtime entries mask the tag of each value that compiled code hands them.
The stable-name table keys a name by the raw reference without its tag.

A lifted strict field of a constructor always holds a pointer to a value in
weak-head normal form. It never holds a pointer to a thunk or to an
indirection. The GRIN lowering evaluates the operand of such a field where
it builds the object, unless the operand is known to point to a value. Thus
the code that reads the field does not evaluate it. A partial application of
a constructor that does not have the operand of such a field is a closure:
its function evaluates the operand and builds the object.

```text
saturated constructor: [header] [fields...]
thunk:                 [header] [owner] [environment...]
partial application:   [header] [fields...]
indirection:           [header] [target]
blackhole:             [header] [owner / reserved target] [environment...]
```

Field zero of a thunk holds its owner and its value.
There are two layouts:

- With an owner word, field zero has no other use, and the free variables start at field one.
- Without an owner word, field zero is also the first free variable.
  A claim and an update replace that free variable.

A program with enumerated eval and apply has thunks without an owner word, because only its own code enters them.
A thunk without free variables always has the owner word.
The entry of a thunk without an owner word loads the free variables, and then it loads the header again.
If another thread claimed the thunk, the entry does not use the free variables, and it evaluates the thunk again.
A single-entry thunk needs no such test, because no thread claims it.
A new thunk does not initialize the owner word, so the pointer bitmap marks it as a word that is not a pointer.
An update writes the result into field zero, so the other free variables stay intact.
A thunk with bit zero names its owner thread, a blackhole queue of its owner, or its value in field zero.
The design of the owner word and the lazy claims is in the blackholing section of
[multi-threaded-rts-design.md](multi-threaded-rts-design.md).

Each info table records the object's identity, populated field count, remaining
logical arity, pointer bitmap, next application-stage table, an optional native
apply entry, and the static reference table of the object's code.
Its `needs_eval` byte is `1` for a thunk and a blackhole, `2` for an indirection, and `0` for a value.
The inline evaluation check of compiled code reads only this byte.
The byte is correct for each header state.
A claimed and an evaluated thunk keep their thunk table, and the collector makes indirections.
Application changes the header to the statically known next table.
Ordinary objects share this static metadata.
A thunk under evaluation retains its original info table and payload.

The Lir lowering gives each closure stage with a remaining arity from one to
four an apply entry, the `backend_entry` of the info table. The entry takes
the values of all remaining argument groups of the stage. Apply sites pass
the context of the thread, the closure, the continuation, and the supplied
values in the `aihc` convention and tail-call that entry. The entry loads captured fields
directly from the closure, takes the supplied values as parameters, and
tail-calls the target function. Each stage gets a generated stub of its own,
so the entry calls the target directly.

One application supplies from one to four argument groups, as in the GHC
eval/apply model. The apply helper for the shape of the groups compares the
remaining arity of a closure with the group count:

- The arity is equal to the group count: the helper tail-calls the entry
  with all the values.
- The arity `k` is less than the group count: the helper pushes a normal
  continuation frame on the thread stack. The frame holds the parent
  continuation and the other groups. Then it tail-calls the
  entry with the first `k` groups and the frame as the continuation. The
  frame applies the result to the groups it holds.
- The arity is more than the group count: the helper builds the partial
  application when the object fits below the heap limit. The object has the
  header of the stage after the supplied groups, the fields of the closure,
  and then the supplied values. No collection runs, so no value moves. If
  the object does not fit, the shared C slow path builds it.
- The function is a partial constructor: the shared C slow path builds one
  partial application with all the supplied values.

Primitive operations have no heap-object tag. A partially applied primitive is
lowered to an ordinary closure whose generated entry makes the saturated
primitive call.

Every updateable object reserves at least two words. A thunk without free
variables has an owner word for this purpose. Evaluating a thunk executes the
entry encoded by its header. The update writes the returned heap pointer into
field zero and sets bit zero of the header. There is no separate cell allocation.

Exceptions have no native heap tag or object representation. They are removed
before native runtime lowering. The final physical tag is the collector's
temporary forwarding marker.

The collector does not copy heap indirections or evaluated thunks of the
generations it copies. When it forwards a pointer to such an object, it
follows the chain and stores the final target, so the copied objects hold no
indirection after a collection. The thunk field of an update frame is the
exception: the collector keeps an evaluated thunk there, because a second
update of the thunk must not write into its value. An indirection of an older generation stays until a collection
copies that generation. Static indirections stay in place, because static
objects do not move. The collector forwards their targets instead.

Run `just aihc-dev fuzz --filter aihc-gc` to test the collector continuously.
The command uses the same GC property as the test suite.
Each batch has its own C driver.
The command releases the driver when the batch stops.
Run this command from the repository or one of its directories.

The fuzz registry gives each property a positive weight.
A weight of 1 selects ten times as many batches as a weight of 0.1.
Each batch has 10,000 successful cases.
The GC property has weight 0.1. Other properties have weight 1.
Use `aihc-dev fuzz list` to see the weights.

The terminal display shows a spinner for each active property.
Counts include completed tests from all workers and all batches for each property.
The display uses decimal prefixes: K, M, G, T, P, and E.
It updates ten times per second.
Press `q` or Escape to stop. Use `--time-limit 30s` to stop after 30 seconds.

Use `--follow` to test each new commit of the selected branch.
The runner looks at the branch of the current checkout once each minute.
If the branch has an upstream branch with only new commits, the runner uses the upstream commit.
The runner builds a new commit in the background, in a worktree under `$XDG_CACHE_HOME/aihc/fuzz/worktrees`.
The first build in a worktree is a full build.
The build log is in `$XDG_CACHE_HOME/aihc/fuzz`.
When the build is ready, the runner stops and starts the new `aihc-dev` with the same arguments.
The known bugs stay in the bug store.
If a commit does not build, the runner continues with the old executable.

The collector has a fuzz test in `Test.Native.GcFuzz`. The test generates
random scripts that build heaps and stacks through the runtime interface,
change them, and force collections. A C driver runs each script against the
runtime. The driver plays the part of compiled code for several threads: it
pushes and enters frames as the continue helpers do, and it gives each
resumption of the scheduler to the thread it names. After every collection
the driver reports the objects, the frames of every live stack, the threads,
the run queue, the MVar waiters, the blackhole queues, the roots, and the
static objects. A model of the same script checks the report.

The model knows no collector policy. After every collection, each object
and frame the model reaches from the roots must survive with the same
content, the ages of the survivors must grow, and the scheduler state must
match. A full collection must keep the reachable set and nothing else. At
the end of a gen2 cycle, the gen2 objects that were dead at its snapshot must
be gone. The scripts cover constructors, closures, thunks, partial
applications, arrays, indirection chains, blackholes, static objects,
reference tables, MVars, threads, every frame kind, pops across chunks,
exceptions, and every root source the collector visits. The generator never
names an object the model says is dead, because no program can resurrect
garbage. The driver process stays alive across cases, so the test can
compile the driver with sanitizers when the C compiler supports them.

The runtime has a verifier for these tests. When the C preprocessor symbol
`AIHC_GC_VERIFY` is defined, every collection ends with a walk of the
objects the roots reach. The walk checks that each reachable object is in
an occupied slot of a live block, that no reachable header is a forwarding
header, that each reachable frame is live in a registered chunk, that the
remembered set holds valid objects, that the
pending frames of a cycle are live, and that the chunks of a stack grow
older from its top. A violation stops the program at the collection that
caused it. The fuzz driver and the GRIN `gc-stress` fixtures run with the
verifier. A release runtime does not pay for the walk.

The cooperative scheduler keeps pending IO requests in managed pinned objects. Suspended threads retain
ordinary action closures or pointers to continuation frames on their stacks. The scheduler hands a selected thread
back to generated code as a resume record, which the Lir resume helper
dispatches with a tail call. All retained closure values and pending-request
continuations are precise collector roots.
Generated code exposes live values to the collector through explicit root slots.

STM transactions, write logs, and timers use the managed heap.
Each record has a header and a distinct runtime object kind.
The collector obtains each size from its C structure.
It traces pointer fields through that structure on both 32-bit and 64-bit targets.
The current transaction of each live thread retains its parent transactions and write logs.
The machine timer heap retains timer variables and final values until expiry.
The heap is an array outside the managed heap, and its elements are roots.
A delay variable is a boxed array of two elements: its value and its timer.
Commit, abort, and expiry remove references without direct memory release.
These records count toward managed allocation statistics and the `-M` limit.

The GRIN primitive description gives fixed allocation bounds for ordinary calls and CPS calls.
The GC stage inserts `ensure-heap` before these calls.
The reservation protects call arguments and values needed after the call.
The existing GC transformation gives relocated roots fresh names.
Lir translates the explicit reservation and the call.

`stmBegin#` reserves three heap slots, and `writeTVar#` reserves four.
`newDelayTVar#` reserves eight slots: four for its TVar of two elements and four for its optional timer.
`newPromptTag#` reserves one slot.
`makeStableName#` reserves four slots.
`newMVar#` and `fork#` each reserve nine slots.
`readMVar#`, `takeMVar#`, and `putMVar#` each reserve five slots for one optional waiter.
CPS call reservations protect the continuation and all pointer arguments.
Each slot has eight bytes on every target.
C size assertions check that runtime records fit these bounds.
Reservations can exceed actual allocation, which statistics measure separately.

These primitives consume reserved heap and must not collect.
Their callees must preserve this contract.

Managed heap allocation does not clear memory in release builds.
Each object initializer must write every field before collection can trace the object.
When the C preprocessor symbol `DEBUG` is defined, `aihc_gc_allocate` clears its allocation for diagnostics.
Runtime records explicitly initialize null links, empty queues, and inactive state in both builds.
`aihc_gc_allocate` checks the available space and cannot collect.
The delay-variable helper initializes its TVar and timer before any further collection.

GRIN snapshot fixtures request GC stress checks with `gc-stress: true`.
The test harness changes generated Lir to select the collector path at each reservation.
It identifies collector blocks by their calls to `aihc_heap_collect`.
It replaces those calls with `aihc_gc_collect` to force a collection instead of a block refill.
A reservation whose slow path enters the function again through a replay helper takes that path every second time.
The helper sets a flag before it enters the function again, and the reservation clears the flag.
The changed helper collects with the arguments in the replay slots as roots before it calls the runtime.
This transformation exists only in test code.
Successful stress fixtures must report at least one collection.
They can specify heap limits through `rts-arguments`.

Thread records are in the global heap, including the initial thread.
`aihc_gc_allocate_global` puts each record in a gen2 slot when the thread starts.
A record never moves, so a `ThreadId#` stays valid when a thread moves to another capability.
The allocation consumes the `fork#` reservation, and the record bytes charge the nursery budget as a pinned block does.
Machine initialization reserves the initial record after GC initialization.
The record has the `AIHC_OBJECT_THREAD` kind.
The collector obtains its size and pointer fields from the C structure.

The resume function, continuation, pointer value, and transaction are roots of the capability.
They are not fields of the global object.
Each collection and the snapshot of each gen2 cycle visit them for every thread that has a stack.
Thus a store into these fields needs no write barrier, and the gen2 marker does not follow them.
The object scan follows only the run queue link, which names another thread record.

The machine retains the current thread and both ends of the run queue.
MVar waiters, blackhole waiters, and pending IO requests retain their threads.
A gen2 cycle decides whether a thread record is live.
An unreachable thread becomes reclaimable after it leaves these runtime queues and other live references.
Its record and its stack stay until the end of the next gen2 cycle or the next full collection.
Thread records count toward managed allocation statistics and the `-M` limit.
Snapshot fixtures reset managed allocation statistics after initialization, so their totals exclude the initial thread.
Process statistics include the initial thread.

Each thread record has a unique number.
The machine assigns number one to the initial thread and increments the number for each new thread.
The number remains at offset eight on every target.
`aihcThreadIdNumber#` reads it with one load.
`myThreadId#` reads the current thread from the machine.

Blackhole waiters and blackhole queues use the managed heap.
Each waiter has a header, thread, continuation, and queue link.
A queue has a header, its owner thread, its thunk, both ends of its waiter list, and the link of the queue list of its owner.
A claimed thunk with waiters names its queue in field zero.
The resumption fields of a thread record include the queues of the thunks that the thread claimed, and they are roots.
The collector traces these fields through the C layout.
Waiter and queue records count toward allocation statistics and the `-M` limit.
Ordinary thunk evaluation allocates no queue.

`aihc_lir_eval` follows indirections and evaluated thunks before it selects a branch.
A ready value requires no reservation or update frame.
The thunk branch pushes a three-slot update frame on the thread stack.
If the push grows the stack and the charge of the new chunk uses the nursery, the branch collects.
It protects the value and the continuation as roots, and then it evaluates the value again.
The new chunk stays empty above the stack pointer for the next push.
The blackhole branch takes a claimed thunk: field zero names a thread record or a queue.
It reserves ten slots, which cover a waiter and a queue on every target.
It protects the resolved value and the continuation as roots across collection.
The thunk branch stores the parent continuation and resolved thunk in the update frame.
It writes nothing into the thunk and transfers to the thunk entry.

A pause claims the thunks of the update frames of a thread.
The thread pauses when it yields, when it blocks on an MVar or a thunk, and when an IO request suspends it.
A collection is a pause too, and the collector claims the thunk of each update frame that it scans.
The pause walks the frames from the top, claims each thunk in the state Thunk, and marks each update frame.
It stops at the first marked frame.
A claim stores the thread into field zero and sets bit zero.
A thunk that the same thread claimed stays as it is: the thread entered the thunk twice.

`aihc_block_on_blackhole` reads the owner from field zero.
When the owner is the current thread, the thread re-entered its thunk, and the runtime stops the program.
Otherwise, it appends a waiter to the queue of the thunk, and the first waiter makes the queue.
The runtime consumes the reserved space without collection.
The scheduler suspends that thread until an update or exception wakes it.

The shared update continuation writes the result into field zero and sets bit zero.
A young thunk that no pause claimed gets the two stores in Lir.
The C update wakes the waiters of a queue of the current thread and removes the queue from its list.
The continuation then evaluates the result with the parent continuation.
Exception unwinding updates a thunk that the thread claimed with the raise, and raises the exception in each waiter.
A thunk that no pause claimed needs nothing, because the entry wrote nothing into it.

`aihc_lir_eval_single_entry` enters a thunk with no update frame, evaluation bit, or reservation.
The compiler uses it only for a thunk that no other evaluation can reach.
The thunk is not updated, and the collector can reclaim it as soon as its entry has loaded its fields.
Each other object goes to `aihc_lir_eval`.

The inline check that compiled code does before an evaluation tests `needs_eval` against zero first.
It reads the byte through the header word without a mask.
A thunk header with tag bits makes the load read `object_kind` or `constructor_index` of the thunk table.
These bytes are not zero, because a table that is not a value has the constructor index 65535.
Only an object that is not a value then tests for an indirection and for a thunk with bit zero alone.
The check follows an indirection to its target.
It also follows an evaluated thunk to its value: field zero names an object that is not a thread record and not a queue.
Both stay until the next collection that copies their generation.

The collector masks the header tags and traces the original thunk layout and static reference table.
For a thunk with bit zero, it traces field zero as well.
The code and the free variables of an evaluated thunk are dead, so the collector does not trace them.
An update continuation retains its thunk while evaluation is in progress.
The owner thread retains its queues, and each queue retains its thunk and its waiters.
This rule applies to both static and heap thunks.
The scheduler does not scan the table to find completed thunks.

`MVar#` uses a managed empty/full cell with separate FIFO queues for
blocked readers, takers, and putters.
A put into an empty cell wakes all blocked readers with the same value.
It gives the value to the first taker, or leaves the cell full.
A take from a full cell returns its old value.
If a putter is blocked, the take installs that putter's value and wakes that putter.

MVars and waiters have distinct object kinds and C layout visitors.
A live MVar retains its value and all queue heads and tails.
Each waiter retains its continuation, put value, queue link, and thread record.
The machine has no list that retains every MVar.
The collector can reclaim unreachable MVars, waiters, and their values, including cycles.
A wake removes the waiter from its queue without direct memory release.
MVars and waiters count toward managed allocation statistics and the `-M` limit.

### Eventlog

Give the RTS option `-l` to write an eventlog in the format of the GHC
eventlog. The default file is the program name with `.eventlog` added, in the
current directory. The option `-ol<file>` changes the file. Read the file with
the GHC tools, for example `ghc-events`, ThreadScope, or eventlog2html:

```bash
./main +RTS -l -N4 -RTS
nix shell nixpkgs#haskellPackages.ghc-events -c ghc-events show main.eventlog
```

The eventlog has these events:

| Class | Events |
| --- | --- |
| Process | `CAPSET_CREATE`, `RTS_IDENTIFIER`, `PROGRAM_ARGS`, `OSPROCESS_PID`, `OSPROCESS_PPID`, `WALL_CLOCK_TIME`, `CAP_CREATE`, `CAPSET_ASSIGN_CAP`, `HEAP_INFO_GHC` |
| `s`, the scheduler | `CREATE_THREAD`, `RUN_THREAD`, `STOP_THREAD`, `MIGRATE_THREAD` |
| `g`, the collector | `GC_START`, `GC_END`, `REQUEST_PAR_GC`, `GC_GLOBAL_SYNC`, `GC_STATS_GHC`, `HEAP_ALLOCATED`, `HEAP_SIZE`, `HEAP_LIVE` |
| `u`, the user events | `USER_MSG` from `traceEvent`, `USER_MARKER` from `traceMarker` |

`-l` alone records all classes. As in GHC, `-l` can take a list of classes:
a letter adds its class, and a minus sign before a letter removes it. For
example, `-l-s` records the collector and the user events. `a` adds all
classes. The runtime accepts the GHC classes `p`, `f`, `T`, and `n`, but it
has no events for them. An unknown class stops the program.

- Each capability writes into its own buffer of 2 MiB. A full buffer goes to
  the file as one block, as in GHC. The exit of the program writes all
  buffers. `flushEventLog` writes them while the program runs.
- A local collection gives `GC_START` and `GC_END` on its capability. A
  collection that stops all capabilities also gives `REQUEST_PAR_GC` and
  `GC_GLOBAL_SYNC` on the capability that leads it.
- `GC_STATS_GHC` gives the generation of the collection (0 for the nursery,
  1 for gen1, and 2 for a full collection) and the copied bytes. The
  collector copies on one thread, and it has no slop and no fragmentation
  count.
- `HEAP_LIVE` is `live_bytes` of the runtime statistics. `HEAP_SIZE` is the
  live bytes and the nurseries of all capabilities.
- `STOP_THREAD` gives the GHC status of the wait: an `MVar`, a black hole,
  STM, a `throwTo`, the end of the thread, or a yield. An IO wait gives the
  status `ThreadBlocked`.
- A thread ID is the low 32 bits of the ID of the thread.
- The `wasm32-wasip3` host has no eventlog. The option `-l` stops a program
  there.

### Heap profile

Give the RTS option `-hT`, `-hi`, or `-he` to write a heap profile in the
format of a GHC `.hp` file. Only `-he` needs a special build. The
default file is the program name with `.hp` added, in the current directory.
The option `-po<stem>` changes the file to the stem with `.hp` added. Read
the file with the GHC tools, for example hp2ps or eventlog2html:

```bash
./main +RTS -hT -i0.05 -RTS
nix shell nixpkgs#haskellPackages.eventlog2html -c eventlog2html main.hp
```

A profile is a sequence of samples. Each sample is one census: the bytes of
the live heap objects, in bands.

| Option | Band of an object |
| --- | --- |
| `-hT` | The kind of the object, for example `CONSTR`, `FUN`, `THUNK`, `MUT_ARR_PTRS`, or `ARR_WORDS` |
| `-hi` | The info table of the object |
| `-he` | The era of the object, for example `1` or `12` |

The `-hT` bands are these:

| Band | Objects |
| --- | --- |
| `CONSTR` | Constructors |
| `CONSTR_PARTIAL` | Constructors that wait for more fields |
| `FUN` | Closures and partial applications |
| `THUNK` | Thunks |
| `BLACKHOLE` | Thunks that a thread evaluates |
| `MUT_ARR_PTRS` | Boxed arrays and mutable references |
| `ARR_WORDS` | Byte arrays, also the pinned byte arrays |
| `FRAME` | Continuation frames that `control0#` copied to the heap |
| `TSO`, `MVAR`, `TREC`, and others | The runtime records |

A band of `-hi` has the name of the function or the constructor of the info
table when the unit of the table has cost centres. Build the program with
`aihc build --profile` to get these names. The name has the kind, the
package, the module, and the function or the constructor, for example
`THUNK:exe:Main:go_thunk` or `CONSTR:containers-0.7:Data.Map.Internal:Bin`.
The band of another info table has the kind and the address of the table,
for example `MUT_ARR_PTRS@0x104f2c3a8`. The runtime tables have no names.
Two info tables with the same name have one band.

A band of `-he` has the number of the era in which the program allocated
the object. The program sets the era with `setUserEra` and
`incrementUserEra` of `GHC.Profiling.Eras`, as in GHC 9.10. The era starts
at 1. Only a program from `aihc build --profile` has era words. In such a
build, each heap object has one more word at its end, after its fields,
and the allocation writes the era there. The collector copies this word
with the object, so a copy or a promotion keeps the era. The static
objects and the stack frames have no era word. The census sorts the
`-he` bands by the era. In a program without era words, `-he` stops the
program with this message:

```text
aihc runtime: the RTS option -he needs a program built with aihc build --profile
```

Refer to `docs/aihc-manual/src/developers/heap-eras.md` for the layout,
the reservations, and the cost.

- The collector takes a census at the end of a full collection, when the
  census interval ended since the last census. The `-i<seconds>` option sets
  the interval, 0.1 seconds by default. With `-i0`, each full collection
  takes a census.
- When the interval ends, the next collection is a full collection. Thus, a
  profile makes more full collections than a run without a profile. A
  program that does not allocate gets no census.
- A full collection runs a whole gen2 cycle. Thus, each object of a census
  is live at that time, except the objects that only a dead gen2 object of
  the remembered set keeps.
- The census counts the objects of gen1, the marked slots of gen2, the large
  objects, and the pinned byte arrays. After a full collection, the
  nurseries are empty. The census does not count the thread stacks, the
  static objects, or the compact regions.
- The bytes of an object are its words. The census does not count the
  unused part of a gen2 slot or of a block.
- The time of a sample is the wall time since the runtime read the option,
  in seconds. The census time is not in the collection time.
- Each census writes its sample to the file at once. The exit adds an empty
  sample.
- The cost of a census is one walk of the live heap. The cost of the
  profile is mostly the full collections.
- The `wasm32-wasip3` host has no heap profile. The options `-h`, `-i`, and
  `-po` stop a program there.

The collector calls `aihc_heap_census` (in `aihc_gc.c`) at the end of
`aihc_collect_stopped`. A gen2 slot is live when its segment has the epoch
of the last cycle and the mark of the slot is set, because the sweep is
lazy. `aihc_heap_profile.c` adds the bytes of each band and writes the
samples. A `-hi` name comes from the cost-centre descriptor after the byte
fields of the info table, as for the cost-centre profiler. The lowering
gives this descriptor to the table of each function object and of each
saturated constructor of a unit with cost centres.

## Static objects

Static objects occupy an object-file data section and never move.
An evaluated CAF contains an indirection into the managed heap.
The collector retains its target only while the CAF remains reachable.
An engine guest calls `aihc_keep_cafs` before it runs code, because code that the engine loads later can refer to an old CAF.
After that call, the runtime records each static thunk that becomes an indirection.
Each full collection and each gen2 cycle then marks the recorded CAFs as roots.

Each info table contains a static reference table (SRT).
The SRT names static objects that the code can reach directly.
It also names the tables of called functions and the entry functions of objects that the code can create.
These entries retain the required CAF values before those objects exist.
This includes thunks, partial applications, and continuation closures.
The collector follows these tables from active code and live objects.
It also follows pointer fields in live objects.

A compiled function passes its table to the collector at each of its safepoints.
After CPS conversion, each call is a tail call.
The active function has no heap object to carry its table, and nothing else records it.
A collection inside a runtime helper passes no table: the helper is reached by a tail call, or by a call whose only continuation is a transfer to heap objects, so the calling function's static references are dead.
Suspended code uses a continuation closure with a table in its info table.

No section and no table lists the static objects. The collector finds them by
address: a pointer outside every region of the managed heap names an object
that never moves. A full collection records the addresses it marks in a hash
set and scans each object once through its info table, so an evaluated CAF
gets its target forwarded like any heap field. A smaller collection scans
only the static objects in the remembered set. A nullary constructor has no
fields, so marking it does nothing.

Every object that compiled code can store in a pointer field carries an info
table. Byte arrays have the `AIHC_OBJECT_BYTE_ARRAY` kind.

Stable names use four managed slots on every target: header, weak referent, hash, and weak lookup link.
Their info tables have the `AIHC_OBJECT_STABLE_NAME` kind.
The GRIN GC stage reserves their memory and protects the referent and caller values before `makeStableName#`.
The Lir runtime unit consumes this reservation without collection.

The machine lookup list does not retain names.
A name does not retain its referent or the next name in the list.
After strong tracing, the collector rebuilds the lookup list from live names with live referents.
It updates moved referents and follows heap indirections to live targets.
It clears dead referents and removes dead entries from the lookup list.
This phase does not allocate memory or start further tracing.

A live name keeps its hash even if its referent dies.
Pointer equality between live names remains valid because collection relocates every strong reference to each name.
Dead names and referents become reclaimable, and name records count toward allocation statistics and heap limits.
The lifetime rule follows [System.Mem.StableName](https://downloads.haskell.org/~ghc/latest/docs/libraries/base-4.22.0.0-66f8/System-Mem-StableName.html).

## Byte arrays and pinned storage

A byte array has two eight-byte descriptor slots followed by its payload, as in GHC.
The slots contain the header and the current size.
The payload always starts 16 bytes after the array, thus compiled code computes its address without a load.
A pinned array has the info table `aihc_pinned_byte_array_info`.
A movable array has `aihc_byte_array_info` when it is mutable and `aihc_frozen_byte_array_info` when it is frozen.
A pinned array does not move, thus a freeze or a thaw keeps its table.
An empty array still has one payload byte.
The object size comes from the current size.
A shrink writes zero to the words that it frees before it stores the new size, and a heap walk skips zero words.

`newByteArray#` uses the movable heap.
Pinned allocations contain their descriptor and payload in one separate block.
Two metadata slots precede the object and contain the list link and complete charge.
The payload is 32 bytes after the block, and the allocators give the block an alignment of 16.
For a larger power-of-two alignment, the allocation puts the block at an offset, so that the payload has the alignment.
The word before the block then holds the alignment, and a flag in the charge word tells the release that the block has an offset.
The pinned operand of an allocation is zero for a movable object and the payload alignment for a pinned byte array.

The GRIN GC stage calls a size helper before each allocation or resize.
The helper checks the size and alignment and computes the complete reservation in slots.
The existing reservation transformation protects the source array and other live pointers.
The Lir allocation functions consume this reservation without collection.
Resize copies into a new array and preserves the pinned table and the alignment.

`aihc_gc_allocate_pinned` consumes the same budget as movable allocation.
It reduces the available space by the complete block charge and updates allocation statistics.
The machine records physical space capacity separately from the available space limit.
The pinned allocation list does not retain its objects.
Strong tracing marks pinned objects through ordinary roots and object fields.
After weak stable-name processing, the collector releases unmarked pinned blocks.
Their charges then become available to later reservations.

An `Addr#` does not retain an array.
A pinned address remains stable only while its array remains live.
Use `keepAlive#` around an action that uses the address, including the complete asynchronous IO operation.
A final `touch#` also keeps its operand live through earlier GC reservations on that control path.
These lifetime requirements follow the [GHC byte-array contract](https://downloads.haskell.org/~ghc/latest/docs/libraries/ghc-internal-9.1401.0-555c/src/GHC.Internal.Prim.html).

GRIN preserves `keepAlive#` as a lifetime scope through simplification.
CPS conversion gives each pointer owner a three-slot continuation frame.
GRIN GC reserves these frames and relocates their arguments.
The collector traces their parent and owner fields.
Continuation dispatch passes through these frames without a result-layout conversion.
This supports abstract result representations and results with multiple registers.
Exception unwinding treats them as ordinary frames.

Foreign operand conversion evaluates other operands before it obtains byte-array payload addresses.
Thus, a collection during operand evaluation cannot invalidate an extracted movable address.
The path and argument-buffer helpers retain their owners while raw addresses are in use.

## Request allocation and roots

`stmWaitRequest#`, `submitIORead#`, `submitIOWrite#`, and `submitIOWait#` reserve sixteen slots in GRIN GC.
`submitIOOpen#` reserves twenty-one slots, which include five slots for its result handle.
`adoptIOHandle#` reserves five slots for a handle.
The runtime consumes these reservations without collection.
The request bound includes two pinned metadata slots.
Requests remain pinned because host calls retain C request addresses across host safepoints.
Handles can move and use `IOHandle#` references.
The GC reclaims handle storage.
Programs must still close open host resources.
Standard handles are static objects with the same header.
Open errors reside in the result handle, so a result never uses an integer as a traced pointer.

`IORequest#` references retain requests before await and after completion.
Only pending operations have scheduler roots.
A request traces its handle, buffer owner, thread, continuation, and next pending request.
Completion removes the scheduler root.
An unreachable completed request can then be reclaimed, even when its result was not consumed.
Result consumption checks the completed state and prevents a second consumption.
The pinned allocation list does not retain objects.

## IO manager

The runtime ABI separates operation submission, scheduler suspension, and
result consumption:

1. A submission primitive consumes reserved memory for an opaque request in the `submitted` state.
2. `awaitIO#` asks the configured backend to make progress. Immediate
   completions continue directly; otherwise the request becomes `pending` and
   retains the current green thread and continuation.
3. Backend polling changes a ready request to `completed` and enqueues its
   thread. A primitive takes the result and changes the request to `consumed`.

Backend workers or readiness mechanisms produce only native completion data;
Haskell continuations are always reconstructed and enqueued on the scheduler
thread. This prevents moving-heap pointers from escaping to an asynchronous
backend. Managed `IORequest#` references supply Haskell heap roots.

IO operations target opaque runtime-owned handles rather than OS descriptor
numbers. Standard input and output are the first preopened handles, while each
backend owns their platform representation. The POSIX backend stores a file
descriptor in each handle, sets it nonblocking, and uses `poll` when buffer
reads or writes report that they would block. Windows can instead store `HANDLE` or
`SOCKET` resources without exposing either representation to generated code.

Reads and writes operate on an offset and length within a pinned `MutableByteArray#` payload.
The collector owns and can reclaim these arrays.
The caller must retain the array through the submission reservation.
A final `touch#` after submission can establish this lifetime.
Submission finds the pinned owner from the payload address and checks the requested slice against its bounds.
The request then retains that owner until result consumption.
Interior payload addresses also retain their owner.
A request rejects a buffer address in the movable heap.
External buffers remain the caller's responsibility.
Use `keepAlive#` around the complete action when a separate Haskell owner controls external storage.
Handles use the same collector and heap budget.
Callers must not access the submitted slice while the request is pending.

`copyAddrToByteArray#` copies an explicit byte count into a checked destination slice.
It does not search for a terminating zero.
The source address must remain valid until the synchronous copy returns.

A non-negative request result is the number of transferred bytes. A non-empty
read returns zero at end-of-file. Either operation can return fewer bytes than
requested, so the future `Handle` layer must resubmit the remaining slice when
it requires a complete transfer. Errors use `-(errno + 1)` in the POSIX proof
of concept. `GHC.IO.Runtime` owns the runtime bindings and generic
suspension (`awaitIO`). `GHC.IO.StdHandles`
exposes buffer allocation, address and indexed byte access, handle operations,
and the standard handles. Text encoding, locking, transfer loops, and full
`Handle` semantics remain above this boundary.
