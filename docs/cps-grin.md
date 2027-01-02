# CPS-GRIN

AIHC represents continuations with ordinary GRIN values instead of adding a
second intermediate language. The compilation pipeline is:

```text
Haskell -> System FC -> GRIN -> CPS-GRIN -> GC-GRIN -> native backend
```

`CPS-GRIN` is GRIN satisfying an additional invariant. Every continuation
which was the body of a source `GrinBind` has been closure-converted into a
generated `GrinFunction`. The transformation stores a closure for that
function with `GrinStore` and invokes it with `GrinApply` when the preceding
expression produces its values.

For example, the shape

```text
%x <- operation
rest %captured %x
```

becomes the equivalent of

```text
%k <- store (P$cps$parent$0/1 %captured)
%x <- operation
apply %k %x

$cps$parent$0 %captured %x =
  rest %captured %x
```

The generated closure captures exactly the variables which are bound at the
original bind and free in its body. Generated names and capture order are
deterministic. The administrative binds needed to receive results from
`GrinStore` and the preceding operation remain GRIN sequencing; they are not
user continuations and are not recursively closure-converted.

There is one exception for the fields of a constructor or a closure.
When a continuation needs two or more fields that one `fetch` or one alternative of a `case` gave, it can capture the pointer of the node.
It then fetches the fields again at its start.
The continuation does this only when it needs the pointer itself, or when the pointer keeps no other value alive.
Without this rule, the frame keeps a field alive that no later code uses.

The pointer keeps no other value alive in these conditions:

- The continuation needs each pointer field of the node.
- The continuation needs a field that holds the node itself, such as the closure of a recursive function in its own environment.
- Each other pointer field was evaluated, and the continuation needs the result or all pointer fields of the result.

## Evaluation

The runtime creates an update frame only when evaluation enters a thunk.
`GrinCpsEval` therefore takes a value and one continuation after its representation argument.
The runtime follows indirections, returns ready values, and suspends on blackholes.
The update frame stores the parent continuation and the resolved thunk.
The update continuation completes the blackhole update before it evaluates the result.

For a non-tail `eval`, CPS also emits `GrinIfWhnf` before normal continuation allocation.
This operation tests the object kind without allocation or suspension.
It sends thunks, indirections, and blackholes to its slow branch.
The other object kinds are already in weak-head normal form.
The generated code has this shape:

```text
if-whnf value
  call after_eval parent captures... value
else
  continuation <- store after_eval(parent, captures...)
  cps-eval value continuation
```

Both branches use the same generated continuation function.
Its parameters are the parent continuation, the captures in the order of the frame fields, and the value.
Thus the function is also the entry of the frame.
The ready branch passes captures directly and creates no heap frame.
The slow branch stores captures in the normal continuation frame.
A continuation frame is on the thread stack and not in the managed heap.
The backend pushes the frame, and the push itself never collects.
Thus the GC pass gives the store of a frame no heap reservation.
The runtime charges each new stack chunk to the nursery, because a minor collection scans each young chunk.
The backend checks the stack chunk one time for the frames that a function pushes.
The cold path of this check collects when the charges used the nursery.
A recursion that does not allocate then collects after about one nursery of stack growth.
See "Thread stacks" in `docs/native-runtime-objects.md`.
The runtime pushes an update frame on the stack when it enters a thunk.
It protects the value and continuation before it allocates a blackhole waiter.

### Variables that need no evaluation

The lowering from System FC emits no `eval` for a variable that points to a value in weak-head normal form.
Such a pointer is the pointer of the value itself, and not the pointer of an updated thunk.
These variables are of three kinds:

- The binder of a lifted case.
- The binder of a lifted strict field of a constructor.
  The lowering evaluates the operand of such a field where it builds the object, unless the operand is such a variable or a static value.
  See the object layouts in `docs/native-runtime-objects.md`.
- A lifted parameter of a local function, when the function has only saturated direct calls and its body evaluates the parameter before it does anything else.
  Each call evaluates the argument, unless the argument is such a variable or a static value.
  A loop over a structure with strict fields gives a field to the next iteration, so the loop does not test the same value again.
  A lazy call of such a function is a thunk of the function only when each such argument points to a value.
  If not, the call is suspended in a function of its own.

### Single-entry evaluation

`eval-once` is an evaluation that no other evaluation of the same thunk can follow.
The heap points-to analysis finds these evaluations in a whole program.
CPS changes `eval-once` to `cps-eval-once`, with the same `if-whnf` shape.
The runtime helper `aihc_lir_eval_single_entry` enters a thunk without an update frame.
It does not set the evaluation bit, and it makes no heap reservation.
The thunk entry continues directly to the continuation of the evaluation.
Thus the thunk keeps its node, and the result is not an indirection.
The analysis proves that the thunk function gives a value in weak-head normal form.
Thus nothing must evaluate that result again.
An indirection or a blackhole goes to `aihc_lir_eval`.
These objects do not occur when the proof is correct.

### Enumerated eval and apply

With `-O2` or `-Os`, a program that uses pointer tags has no indirect call of a thunk or of a closure.
`--lto` with `-O0` or `-O1` does not make this change.
The compiler has the whole program, thus it knows each thunk and each closure.
This is the model of the original GRIN papers.
`--object-model=indirect` selects the model with info tables for such a program.
The packages of the store are the same for the two models, because only the link reads the option.

`Aihc.Grin.Enumerate` changes the direct GRIN program:

- `eval-enter NAME` is an evaluation with a function of its own.
  The function has one `tag` alternative for each thunk that the evaluation can get.
- An application is a call of a function with one `tag` alternative for each closure that the applied value can be.
  The alternative calls the function of the closure, makes a larger closure, or calls and then applies the result.

The points-to analysis gives the sets.
An evaluation with more than 12 thunks uses the function for all thunks of the program.
All applications with more than 12 closures and the same layout share one function.
That function has only the closures that one of these applications can get.
In that function, a closure that gets too many groups needs a frame for the other groups.
All alternatives with the same number of first groups call one function that makes the frame.
Two sites with the same set use the same function.
The compiler merges identical functions before this change.
After it, two copies of a function can call different functions, and then they are not identical.

```text
$apply f a = case f of
  tag (CgetInt [[lifted]]) x -> call getInt x a
  tag (Cplus [[lifted]]) x y -> call plus x y a
  _ -> apply f [[a]]
```

The default alternative is for an object without an alternative.
If each object in a complete set has an alternative, the function has no default alternative.
The set of an applied value can also have constructors with all their fields.
No application gets such an object, thus these constructors do not need an alternative.

The CPS transformation makes the functions of the evaluations, and one function for all thunks.
The default alternative of such a function is for an object that is not one of its thunks.
It goes to `aihc_lir_evaluated`, which returns the value of an evaluated thunk or of an indirection.
An evaluation site tests only the tag of the pointer.
Each object without a tag goes to the function, thus the site has little code.
The address of a static thunk never has a tag.
Thus the evaluation of a static thunk reads its header, and it uses the value of an evaluated thunk without a frame.
Generated code does not call `aihc_lir_eval`.
It calls `aihc_lir_eval_slow` only for these cases:

- A different thread evaluates the thunk.
- An exception interrupted the evaluation of the thunk.
- The thread must stop at a safepoint. The function tests this for each object, thus the site does not test it.
- The frame does not fit in the stack chunk.

It also makes one function for each layout of the last argument group of a closure.
The runtime calls these functions when it enters an object.

Each thunk updates itself.
Its entry takes the pointer of the thunk and the continuation, and it loads the fields.
Thus an alternative of the function is only a jump to the entry.
An update frame holds the pointer of the thunk only when the evaluation of the body needs a frame.
A reservation at the start of the entry can run a collection or a different thread.
Then the runtime evaluates the thunk again, because the thunk can have a value.

The points-to analysis finds the thunks that one evaluation at most enters.
If each thunk of an entry is such a thunk, the entry does not update the thunk.
It pushes no update frame, and it gives the value directly to the continuation.
Thus the thunk also needs no space for the node that replaces it.

The header of each thunk, closure, and constructor is a tag word, which includes the number of its tag.
A function with many alternatives selects one with a switch on that number.
The numbers of the tags in one large case are together, thus its branch table has few empty slots.
Thus the function does not read an info table.
See the section about tag words in [native-runtime-objects.md](native-runtime-objects.md).

These indirect transfers stay:

- The return to a continuation frame.
- The start of a function again after a collection. See `HelperReplayEntry`.
- The call of a foreign function pointer.
- The branch table of a large switch. A slot whose block only calls a function jumps directly to that function.

A program without pointer tags, without the points-to analysis, or with `--object-model=indirect` uses the entry in the info table.
The entry unit of the executable then defines the functions that the runtime calls.

### Constructors in registers

`Aihc.Grin.NodeResults` runs after the enumeration and before the CPS transformation.
It runs with `-O2` only, because the second versions make the text larger.
It does not run with `--object-model=indirect`.
Before it, each function returns a constructor as a heap pointer.
Many callers examine the constructor immediately, and then the object is garbage.

A function gets a second version when each of its tails gives a known constructor.
The second version returns the constructor in registers, with the layout of an unboxed sum:

- The first register holds the number of the constructor. A set with one constructor has no such register.
- The subsequent registers hold the fields. Constructors with fields of the same representation use the same registers.
- A result can use a maximum of eight registers. If a constructor needs more, the function has no second version.

```text
$find_node key value -> (# int, lifted #) = case key of
  0 -> constant 1 0
  1 -> constant 0 value
  _ -> call $find_node (key - 2) value
```

A tail can also evaluate a value.
The second version then evaluates the value in a frame of its own, and it reads the fields from the object.
It does this only when each thunk that the evaluation can enter pushes an update frame.
If not, a loop through these thunks would use more and more stack.

A call uses the second version when its caller examines the result.
The caller tests the number, and it reads the fields from the registers.
If a path of the caller needs the object, the caller stores the object on that path only.

A thunk must keep its value, thus the evaluation of a thunk returns a heap pointer.
If a thunk body ends with a call, the body uses the first version.
The second version would need one more frame to store the object, and this makes programs slower.

If all callers use the second version, the first version goes.
If a large function needs both versions, the first version calls the second version and stores the object.
The pass also removes each store whose object no code uses after this change.
A function with an abstract result keeps its body, because `forward` cannot return a new object.

### Fetch

`fetch (TAG) value` reads the fields of a node in weak-head normal form.
The compiler knows the tag, and nothing checks it at runtime.
The results are the fields in their order.
A direct call of a closure function uses `fetch` to get the stored fields of the closure.
`fetch` is a direct expression: it does not allocate, collect, or transfer control.

## Final uses and abstract results

`touch# owner` is a final use of `owner` for liveness analysis.
It emits no machine instruction after the GC stage records its roots.
For a known result layout, `keepAlive#` becomes an ordinary action call, a final touch, and a return of the result.
The CPS stage captures the owner in an ordinary continuation closure.
The GC stage reserves that closure and records its pointer fields.

An abstract result has no register layout at this point.
An empty bind can receive that result only when its body contains final touches followed by `forward`:

```text
() <- apply @forwarded (action :: BoxedRep Lifted) ()
() <- primitive-call @(TupleRep []) touch# (owner :: BoxedRep Unlifted)
forward
```

`forward` passes the complete result through unchanged.
The linter rejects a concrete result binder or an operation other than a final touch before this return.
Such an operation could require roots for result registers whose layout is unknown.

The CPS stage uses an ordinary closure with `ContinuationFrameForward` for this body.
Its first field holds the parent continuation.
Its other fields hold the captured values, with the standard pointer bitmap.
The runtime passes every result register to the parent without an entry call.
Exception and continuation capture operations use the normal closure fields.
This frame needs no separate object kind, allocator, or collector case.

## Boundary and invariants

`toCpsGrin` is the only constructor for `CpsGrinProgram`; its data constructor
is private. Backends accept `CpsGrinProgram`, not `GrinProgram`, so normal API
use cannot bypass the pass or accidentally apply it twice. Both the main unit
and every cached dependency SCC cross this boundary before native code
generation.

Throw and catch nodes are rejected at this boundary. Exception control must be
lowered to ordinary GRIN control flow before CPS conversion. This keeps
CPS-GRIN's continuation model singular instead of retaining an implicit second
exception continuation.

The ordinary `.grin` artifact remains the direct-style input to the pass. It
is the lowered program after `Aihc.Grin.Simplify`, which resolves what a body
statically knows about its heap objects: an `eval` of a constructor or closure
node is the pointer itself, an `apply` of a known closure is a direct call or a
larger closure, a `case` on a known constructor takes its alternative, and a
`store-rec` group keeps only its cycles. When
`--keep-grin` is used, AIHC also writes `.cps.grin` and `.gc.grin`. The latter
is the exact program consumed by the native backend: each managed `store` is
preceded by `ensure-heap`, whose live pointer operands are returned under fresh
SSA names, and is then represented by `store-unchecked`. A recursive store
group receives one reservation covering the complete group.

The native runtime uses a semispace collector, a stop-the-world copying
collector. Static constructor and function info tables describe object identity,
populated pointer fields, the next application stage, and the tracing layout the
collector walks. Application advances the header to the next static info table,
so heap objects need only a single tagged info-table pointer before their
payload fields.

## Cooperative scheduling

`fork#`, `yield#`, and the operation-independent `awaitIO#` are CPS primitive
calls. Concrete IO operations are ordinary foreign calls which submit opaque
runtime requests over stable pinned `MutableByteArray#` slices and later consume
their results.
Consequently, adding a file, socket, timer, or process operation does not
require a new compiler primitive.

Suspended computations remain ordinary continuation frames on the stack of
their thread. Runnable and blackhole-blocked threads retain pointers to those
frames in runtime resume records; pending IO requests retain the blocked thread and continuation until
the backend reports completion. These pointers are collector roots. The
collector scans each frame that it reaches through them, so scheduling does
not introduce a native stack-scanning convention.
Each request also retains its unmanaged buffer allocation and slice. That
allocation cannot move while a backend owns its address and is not a collector
root.

The central scheduler drains ready requests before selecting a runnable thread
and blocks in the configured IO backend only when requests are pending and no
green thread can run. The first native backend uses POSIX `poll`; the request
boundary is intended to admit io-uring, IOCP, kqueue, and WASI implementations
without changing Haskell code, System FC, or CPS-GRIN.

Native saturated applications bypass that area: the closure's application-stage
info table selects generated code which loads captured fields and supplied
values into backend argument registers before tail-entering the function.
The WebAssembly adapter grows and reuses a machine-owned argument vector
instead of requiring a whole-program arity bound or allocating a vector for
every transfer.
