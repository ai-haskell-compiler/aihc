# Weak pointers and finalizers design

This page gives the design of weak pointers, finalizers, and the GC requests of `System.Mem` in the native runtime.
Stages 1 to 4 are in the compiler. Stage 5 is not.
The [implementation](#implementation) gives the differences from this design.
The [stages](#stages) give the order of the work.

## Problem

A weak pointer in GHC has a key, a value, and an optional finalizer.
The weak pointer does not keep its key alive.
When the key becomes unreachable, the collector makes the weak pointer dead, and a new thread runs the finalizer.

Before stage 2, AIHC did not have these semantics.
`mkWeak#` in `core-libs/aihc-prim/src/GHC/Prim.hs` made a `MutVar#` that held the value and the finalizer.
The cell ignored the key, and the cell kept the value alive.
A weak pointer died only when the program called `finalizeWeak#`.
The operations `performGC`, `performMajorGC`, `performBlockingMajorGC`, and `performMinorGC` in `System.Mem` did nothing.

These packages showed the problem:

| Package | Result |
| --- | --- |
| reactive-banana | 6 of 34 tests fail. The tests free part of a network, call `performMinorGC` and `yield`, and then count the nodes that finalizers did not remove. |
| Packages that use `newForeignPtr finalizerFree` | The memory is not released, because the finalizer of a `ForeignPtr` never runs. |
| Caches and interning tables that use `mkWeakPtr` | An entry stays in the table, because its weak pointer never dies. |

A program with this limit runs, but it can use more memory than with GHC.
A program that counts finalizers, as reactive-banana does, gets a different result.

## Goals

- Give the GHC semantics of `mkWeak#`, `mkWeakNoFinalizer#`, `deRefWeak#`, `finalizeWeak#`, and `addCFinalizerToWeak#`.
- Run each Haskell finalizer in a new Haskell thread after the collection that finds its key dead, as GHC does.
- Make `performMinorGC` and `performMajorGC` start a collection.
- Keep the pause bound of [gc-design.md](https://github.com/ai-haskell-compiler/aihc/blob/main/docs/gc-design.md).
  The weak pointer work of a minor collection must not depend on the live data in gen2.
- Use one design for the AMD64, ARM64, LLVM, and wasm32 backends, as the collector does.

## Non-goals

- An order of finalizers. GHC does not give one, and this design does not give one.
- A guarantee that a Haskell finalizer runs before the program stops. GHC does not give one.
- A change to the GRIN interpreter. The interpreter keeps the current semantics, and its tests do not depend on a collection.
- Resurrection of threads that are blocked indefinitely. That is a different feature of the GHC collector.

## Semantics

These rules are the rules of `System.Mem.Weak` in GHC.
An object is reachable when one of these conditions is true:

1. The object is a root.
2. A reachable object other than a weak pointer refers to the object.
3. The object is a weak pointer and its key is reachable.
4. The object is the value or the finalizer of a weak pointer whose key is reachable.

Rules 3 and 4 make a weak pointer an ephemeron.
A value that refers to its own key does not keep the key alive.
A finalizer that refers to its key does not keep the key alive.

A weak pointer object that is unreachable does not cancel its finalizer.
The finalizer runs when the key dies, also when no other object refers to the weak pointer.

When the collector finds the key of a weak pointer dead, it does these steps:

1. It makes the weak pointer dead. `deRefWeak#` then gives `0#`.
2. It keeps the finalizer and the C finalizers alive.
   The finalizer can refer to the key, so the key stays alive for the finalizer.
3. It puts the weak pointer on the queue of finalizers that the scheduler starts.

`finalizeWeak#` makes a live weak pointer dead and gives its finalizer to the caller, as today.
A weak pointer that is dead does not run its finalizer again.

A key that is a static object never dies.
A key that is a heap indirection is the target of the indirection, as for stable names.
A key of an unlifted type, such as `MutVar#`, `MVar#`, `TVar#`, `ThreadId#`, or `MutableByteArray#`, is the heap object itself.
reactive-banana and `mkWeakIORef` use a `MutVar#` key for this reason.

## The weak object

The weak pointer becomes a runtime object with its own info table kind, `AIHC_OBJECT_WEAK`.
It replaces the `MutVar#` cell of `GHC.Prim`.

| Slot | Content | Traced as |
| --- | --- | --- |
| 0 | Header | - |
| 1 | Key | Weak. The collector does not trace it. |
| 2 | Value | Strong only when the key is live |
| 3 | Haskell finalizer, or a null pointer | Strong only when the key is live, and always when the weak pointer dies |
| 4 | List of C finalizers | Same as slot 3 |
| 5 | Link in the weak list of its generation | Not traced. The collector rebuilds the list. |
| 6 | State: live or dead | - |

A C finalizer is a small record: a function pointer, an environment pointer, a flag that tells if the environment is present, and the data pointer.
This is the `addCFinalizerToWeak#` record of GHC.
Today the base library keeps C finalizers as Haskell closures in the cell.

The GRIN GC stage reserves the memory of `mkWeak#` and `mkWeakNoFinalizer#`, as it does for `makeStableName#`.
The runtime unit puts the new object at the head of the young weak list of the capability.

## Weak lists

Each capability has a weak list for the nursery and one for gen1.
The machine has one weak list for gen2.
GHC also keeps one weak list for each generation.

A weak object moves to the list of its new generation when a collection copies it.
Thus a minor collection reads only the weak lists of the generations that it collects.

## Minor collection

A collection of the generations up to `g` adds these steps after the strong copy of the roots and the remembered set:

1. **Ephemeron loop.**
   For each weak object on the weak lists of the generations up to `g`, look at the key.
   The key is live when the collection copied it, or when the key is in an older generation, or when the key is static.
   For each weak object with a live key, copy the weak object, the value, and the finalizers.
   Move the weak object to the list of its new generation, and then scan the new copies.
   Do the loop again until it moves no weak object.
2. **Dead weak pointers.**
   Each weak object that stays on the lists has a dead key.
   Copy the weak object and its finalizers, and scan them.
   Set the state to dead, and clear the key and the value.
   Put the weak object on the finalizer queue of the machine.
3. **Stable names.**
   Update the stable names after step 2, as today.
   A key that a finalizer keeps alive is then live for its stable name too.

The first pass of step 1 reads each weak object one time.
Each later pass reads only the weak objects that are still on the lists.
In the worst case, a chain of weak pointers where each value is the key of the next one makes the loop quadratic in the number of young weak objects.
The nursery size bounds that number, so the pause bound stays true.
GHC has the same worst case.

A key in gen2 is live for a minor collection.
Thus a weak pointer whose key is in gen2 dies only at the end of a gen2 cycle.

## Gen2 cycle

A gen2 cycle uses incremental snapshot-at-the-beginning marking.
The weak pointer work goes into the termination of the cycle.

1. **Ephemeron slices.**
   When a slice finds the mark stack and the mark buffer empty, the cycle does not end yet.
   The slice reads the gen2 weak list from a cursor.
   For each weak object with a marked key, it pushes the value and the finalizers on the mark stack.
   The slice stops at its byte budget, as for other mark work.
   When a full pass of the list pushes nothing and the stacks are empty, go to step 2.
2. **Dead weak pointers.**
   Each weak object with an unmarked key is dead.
   Push its finalizers on the mark stack, and mark them in later slices.
3. **End.**
   When the mark stack is empty again, set each dead weak object to dead.
   Remove it from the gen2 list and put it on the finalizer queue.
   Then drop the stable names and the pinned blocks, as today.

The mutator runs between these slices.
Two operations can then reach an unmarked object without the deletion barrier:

- `deRefWeak#` can give a value that is not marked yet.
  The mutator can store that value in a young object, where a store takes no barrier.
  Thus, while a cycle is active, `deRefWeak#` shades the value.
  This is a read barrier on one operation only, and GHC has the same barrier in its non-moving collector.
- `finalizeWeak#` gives the finalizer to the caller.
  It shades the finalizer for the same reason.

A key that is unmarked at step 2 was unreachable at the snapshot and was not reachable after it.
The snapshot invariant of the cycle gives this property.
Thus no mutator can make such a key reachable again before step 3.

A weak object that the cycle promotes into gen2 is allocated marked, as other promoted objects are.
Its key is not traced through the weak object.
The mutator had the key when it made the weak pointer, so the key was reachable at the snapshot or is newer than the snapshot.

A full collection runs the same steps in one pause.

## Finalizer threads

The finalizer queue is a root of the machine.
After a collection, the scheduler starts one Haskell thread for each batch of queued weak objects.
The signal deliveries use the same mechanism, so the scheduler has a model for it.

The thread runs a batch action of the base library, `GHC.Weak.Finalize.runFinalizerBatch`, as in GHC.
The action runs the Haskell finalizer of each weak object in the batch.
An exception in one finalizer does not stop the other finalizers.
The base library gives the action to the runtime one time, at the first `mkWeak#` with a finalizer, as it does for the signal dispatch action.

The C finalizers of a dead weak object run in the scheduler before the batch thread starts.
They are C functions and do not need a Haskell thread.

At program exit, the runtime runs the C finalizers of every live weak object.
GHC does this so that `ForeignPtr` finalizers release foreign resources.
The runtime does not run the Haskell finalizers at exit.

## GC requests

| Function | Change |
| --- | --- |
| `performMinorGC` | A runtime call that collects the nursery of the current capability. |
| `performMajorGC` | A runtime call that does a full collection. It then starts the finalizer threads. |
| `performBlockingMajorGC` | The same as `performMajorGC`. The call returns after the collection. |
| `performGC` | The same as `performMajorGC`, as in GHC. |

A full collection runs a whole gen2 cycle in one pause.
This is the only pause that does not have the bound of the design.
The program asks for it, so the bound does not apply.

reactive-banana calls `performMinorGC` and then `yield`.
After this change, the minor collection queues the dead weak objects, and `yield` lets the finalizer thread run.

## `ForeignPtr`

`GHC.ForeignPtr` keeps the finalizers of a `ForeignPtr` in an `IORef` today, and only `finalizeForeignPtr` runs them.
After the weak object exists, `addForeignPtrFinalizer` makes one weak pointer on the `MutVar#` of that `IORef`, as GHC does.
The finalizer of the weak pointer runs the finalizers of the `ForeignPtr`.

The operand of `touch#` and `keepAlive#` already stays alive in the GRIN GC stage until that point.
Thus a `ForeignPtr` cannot die while `withForeignPtr` uses its address.
A test must show this property before stage 4.

## Other targets

The wasm32 runtime uses the same collector code, so it gets the same semantics.
The Template Haskell sandbox runs in wasm32, so splices get them too.
The GRIN interpreter keeps a weak pointer alive until `finalizeWeak#`.
Its documentation must say this.

## Tests

The tests use the existing harnesses.

| Test | Layer | Defect that it finds |
| --- | --- | --- |
| A key becomes unreachable, then `performMinorGC` and `yield` | Eval fixture | The finalizer does not run, or `deRefWeak` gives the value. |
| A value that refers to its key | Eval fixture | The value keeps the key alive. |
| A finalizer that refers to its key and reads it | Eval fixture | The key is freed before the finalizer runs. |
| A weak pointer whose key is in gen2, then `performMajorGC` | Eval fixture | The cycle does not find a dead gen2 key. |
| A live key after `performMajorGC` | Eval fixture | The collector kills a weak pointer whose key is live. |
| Weak objects in the GC fuzz model | `gc-fuzz` | A minor collection or a cycle breaks the ephemeron rules. |
| `deRefWeak#` during an active cycle | `gc-fuzz` | The read barrier is missing and the value is freed. |
| reactive-banana test suite | Hackage survey | The end-to-end result. |

The GC fuzz model checks reachability, not policy.
It must learn rules 3 and 4 of the [semantics](#semantics).
`AIHC_GC_VERIFY` must check that no live weak object has a freed key, value, or finalizer.

## Stages

Each stage leaves the compiler shippable and is one PR or a short series.

1. **GC requests.** Implement `performMinorGC` and `performMajorGC`.
   Weak pointers do not change.
   This stage is useful alone, because some tests call these functions to measure memory.
2. **Weak object.** Add `AIHC_OBJECT_WEAK`, its allocation, and the weak lists.
   The collector traces every slot strongly, so the semantics do not change yet.
   `deRefWeak#`, `finalizeWeak#`, and `addCFinalizerToWeak#` use the new object.
3. **Minor collections.** Add the ephemeron loop, dead weak pointers, the finalizer queue, and the finalizer threads.
   Weak pointers with young keys now die.
4. **Gen2 cycles.** Add the ephemeron slices, the termination steps, and the read barrier of `deRefWeak#` and `finalizeWeak#`.
   Weak pointers with old keys now die.
5. **`ForeignPtr`.** Attach a weak pointer to each `ForeignPtr` that has finalizers.
   Run the C finalizers at exit.

## Implementation

The runtime has these differences from the design:

- A weak object goes on the list of the youngest generation of the weak object, its key, and its referents.
- With two or more capabilities, a weak object is local when its key is a `MutVar#`, an `MVar#`, a `TVar#`, or an array of the local heap.
  Only a collection moves such a key into gen2, because a copy of a mutable object is not correct.
  A local collection finds the key dead without a stop of the other capabilities.
- With two or more capabilities, each other weak object is global.
  `mkWeak#` promotes its key, value, and finalizer, as a store into a global object does.
  A promotion can copy a key of these types, and a weak object of the original would not know the copy.
- When a collection moves the key of a local weak object into gen2, the weak object, its value, and its finalizers go into gen2 in the same collection.
  Thus a gen2 key has no local weak object, and a gen2 weak object names no object of a local heap.
- Each capability has its own finalizer queue and its own finalizer thread.
  A collection with a stop moves all survivors into gen2, so it puts all dead weak objects on the queue of its capability.
  The finalizer thread does not move to another capability, because its queue can name local objects.
  The thread takes the dead weak objects from the queue one at a time.
  The finalizer thread is not a reason to move the thread that the collection interrupted to an idle capability.
  The scheduler starts the thread at the front of the run queue.
  Thus the finalizers usually start before a thread that calls `performGC` continues.
  A finalizer that blocks or yields lets that thread continue before the finalizer completes.
  If a program must know that a finalizer completed, it must use a separate synchronization, for example an `MVar`.
- A foreign finalizer that raises an exception stops the finalizers of its weak object.
  The finalizers of the other weak objects run.
- A lock orders `finalizeWeak#` and `addCFinalizerToWeak#`.
  When another thread adds a foreign finalizer during `finalizeWeak#`, `finalizeWeak#` reads the finalizers again.
- `deRefWeak#` reads the value before the state.
  A kill clears the value after it changes the state, thus `deRefWeak#` never gives a cleared value.
- The GRIN interpreter has no collector.
  Its weak pointers die only when the program calls `finalizeWeak#`.

## Open points

- The size of a finalizer batch. GHC puts all dead weak pointers of one collection in one batch.
  A large batch makes one long thread, and a small batch makes many threads.
- Local heaps. The [multi-threaded runtime design](https://github.com/ai-haskell-compiler/aihc/blob/main/docs/multi-threaded-rts-design.md) promotes an object when it escapes its capability.
  A weak object whose key escapes moves into gen2 at that time.
  A weak object with an immutable key is global from its start, and only a gen2 cycle finds its key dead.
- The cost of `deRefWeak#`. The read barrier is one test of the cycle state.
  A measurement must show that this cost is small for programs that use weak pointers in a hot loop.
