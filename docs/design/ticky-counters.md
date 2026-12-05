# Ticky counters in AIHC

## 1. Purpose

GHC has ticky-ticky counters (`-ticky`). They count entries, allocation,
unknown calls, and thunk updates for each closure of the program. Earlier
optimization sessions used GHC-built compilers to get these numbers. We do not
use GHC. Thus, AIHC must have its own counters. See "Observability to port
from GHC" in `docs/optimization-practices.md`, priority 1.

The counters must answer these questions about the self-compile:

- Which functions allocate the most bytes, and which objects do they allocate?
- Which functions run the most times?
- Which functions make unknown calls that miss the fast path of the apply
  code?
- Which evaluations enter a thunk, and which evaluations find a value?
- How many thunks do we make, enter, and update?

The counters must work at -N12 on the full local step of the stage 2 build.
The counts must be exact, also with 12 capabilities.

## 2. What AIHC has now

| Tool | What it counts | Limits |
| --- | --- | --- |
| `--profile-allocations` | Objects and words for each info table, in each unit | No allocating function. One shared counter pair for each info table: capabilities lose counts of each other, and all capabilities write the same cache lines. |
| `--profile` | Time and allocation samples by late cost-centre stack, and folded stacks | Samples, not counts. |
| `AIHC_RTS_STATS` | Total allocation, GC count, GC time | Totals only |

The allocation counters are in `countAllocation` in
`bin/aihc/compiler/lir/src/Aihc/Lir/Lower.hs`. Each unit has a table
(`AihcAllocationTable`). The first count of a unit registers the table with
the runtime (`aihc_allocation_profile_register`). The ticky design keeps the
table and the registration, and it corrects the two limits in the first row.

## 3. Where to put the counters

Put all counters in the Lir lowering (`Aihc.Lir.Lower`). Do not put them in
FC or GRIN.

- The lowering runs after all FC and GRIN optimizations. Thus the counters
  count the optimized program, as `-fprof-late` does in GHC.
- The GRIN program of a ticky build is the same as the GRIN program of a
  normal build. The counters cannot change an optimization decision.
- The lowering already knows each event: each function entry
  (`lowerFunction`), each allocation (`allocateNode`), each application
  (`GrinCpsApply`), and each WHNF test (`compileIfWhnfWith`,
  `compileForce`).

The unit of a count is one GRIN function. CPS conversion splits one Haskell
binding into a function and its continuations. The report can add the
continuations to their binding (see section 7).

## 4. Counter layout

### 4.1 One row for each capability

Each unit has one counter array in its internal data,
`aihc_ticky_counts`. The array has one row for each capability. A row holds
all counters of the unit. Each row starts on a new 128-byte line, because the
Apple M-series cache line is 128 bytes. Thus two capabilities never write the
same cache line.

```text
aihc_ticky_counts of a unit with K counters:
  row 0 (capability 0): counter 0 .. counter K-1, padding to 128 bytes
  row 1 (capability 1): counter 0 .. counter K-1, padding to 128 bytes
  ...
  row 63
```

The address of counter `k` is:

```text
aihc_ticky_counts + capability->ticky_index * row_bytes + 8 * k
```

`row_bytes` is a constant of the unit. `ticky_index` is a new field of the
capability, at a fixed offset that the lowering knows, as
`capabilityProfileCodeOffset` is. The capability is in a register
(`contextBase`). Thus one increment is a load of the index, a multiply, an
address add, and a load, an add, and a store. The Lir simplifier can keep the
row address of a function in a register between two increments.

Each count is a plain load, add, and store. It needs no atomic operation,
because only one OS thread runs a capability at a time. A Haskell thread can
move to a different capability between two counts. That does not change the
sum of the rows.

### 4.2 The capability limit

The array has 64 rows. Thus a ticky program supports a maximum of 64
capabilities. If `-N` asks for more, the runtime stops at start with a clear
message. The array is zero-initialized data, so the host gives pages only for
the rows that a capability writes. A unit with 10,000 counters reserves 5 MB
of address space and uses 80 KB for each active capability.

The wasm32 hosts have one capability. On these hosts the array has one row.

We selected this layout over a runtime slab with a base offset for each unit.
The slab needs a registration before the first count of a unit, and each
count then needs one more load. The fixed rows need no runtime assignment.

### 4.3 Registration

The unit table of `--profile-allocations` gets two more fields: the row count
and `row_bytes`. Registration stays lazy. Only the entry counter of a function
does the registration check: if the old count is zero, a cold block calls the
registration. Each other counter is in a function that already counted its
entry, so it needs no check. The present code does the check at each
allocation count, and this design removes it from those sites.

### 4.4 Global counters

The apply helpers, the eval helpers, and the C runtime do not belong to one
function of the program. Their counters are in a global block in the
capability, at `capability->ticky_globals`. The runtime allocates the block
for each capability at start. Generated code reaches it with one more load.

## 5. Counters

### 5.1 Counters of each function

| Counter | Where the lowering adds it | GHC analog |
| --- | --- | --- |
| `entries` | At the function entry, beside `storeProfileEntry` | Entries |
| `site <info>` objects | At each allocation of a node in `allocateNode`, one counter for each (function, info table) pair. The bytes are the objects multiplied by the static size of the node, so they need no counter. | Alloc |
| `site <info>` objects and bytes | At each dynamic allocation (`GrinAllocate`), for example an array | Alloc |
| `unknown_calls` | At each `GrinCpsApply` site, before the fast-path test | Unknown calls |
| `apply_misses` | In the cold block of a `GrinCpsApply` site that goes to the apply helper | None |
| `evals` | At each WHNF test | None |
| `evals_entered` | In the slow branch of a WHNF test: a thunk entry or an eval helper call | None |

A continuation frame does not allocate on the heap. Its push is on the stack
of the thread. Thus `allocateNode` adds no site counter for a frame, as the
present allocation counters do.

From the site counters, the report also calculates `allocd` for each
function: the objects and bytes with the info table of that function. These
are the thunks and closures of the function, from all allocation sites. The
entries of a thunk function are the entries of its thunks.

### 5.2 Global counters

| Counter | Where | Meaning | GHC analog |
| --- | --- | --- | --- |
| `apply_exact <n>` | Apply helper, `exact` block | Closure with arity n, entered | `SLOW_CALL_FUN_CORRECT` |
| `apply_partial <n>` | Apply helper, `partial` block | Closure takes more groups, partial application made | `SLOW_CALL_FUN_TOO_FEW` |
| `apply_over <n> <k>` | Apply helper, `over_k` block | Closure takes k of n groups, apply frame pushed | `SLOW_CALL_FUN_TOO_MANY` |
| `apply_slow <n>` | `aihc_apply_slow` | The runtime did the application | The other `SLOW_CALL_*` counters |
| `apply_indirections` | Apply helper, `indirection` block | Indirections followed before an application | None |
| `eval_follow` | WHNF test, follow block | Indirections followed | `ENT_PERM_IND` |
| `eval_claimed` | WHNF test, owner block | Thunk claimed by a different thread | `ENT_BH` |
| `eval_thunk_update` | Inline force and `aihc_lir_eval` | Updatable thunk entered, update frame pushed | `UPDF_PUSHED` |
| `eval_thunk_single` | `aihc_lir_eval_single_entry` | Single-entry thunk entered | `ENT_DYN_THK_SINGLE` |
| `updates` | `aihc_update_blackhole` | Thunk updated with its value | The `UPD_*` counters |
| `rts_alloc` objects and bytes | Each heap allocation in the C runtime | Allocation that no function of the program did | `ALLOC_RTS` |
| `heap_checks_failed` | Collection entry from a heap check | Nursery full | `HEAP_CHK_ctr` |

The apply and eval helpers of a ticky unit add counters. Thus they are
different code from the helpers of a normal unit. A ticky helper gets a
different symbol, for example `aihc_lir_ticky_apply_<shape>`. Then a link of
ticky units and normal units cannot select the wrong helper.

## 6. Build modes

### 6.1 The flag

`aihc build --ticky` instruments all units of the build, also the
dependencies. Add `ticky` to the store key in `Aihc.Cli.Install`, beside
`profile-allocations` and `profile`. A ticky unit then has its own store
entry.

`aihc build --ticky=local` instruments only the local packages. The
dependencies come from the normal store. This mode fits the fast tier in
`docs/optimization-practices.md`. It does not count the code of `base` or
`containers`. The report then gives the allocation of the dependencies only
as a remainder (section 7.2).

The flag does not need `--lto`. Each unit has its own counters, as each unit
has its own allocation counters now.

### 6.2 The relation to the present flags

The site counters give all data of `--profile-allocations`, and they also
give the allocating function. After ticky lands, make `--profile-allocations`
write its `allocations` field from the ticky counters. Then remove the old
counters. This gives one instrumentation and one store variant less.

`--ticky` and `--profile` can go in one build. Do not use the time
profile of such a build, because the counters change the time.

## 7. Output

### 7.1 The file

At exit, the runtime adds the rows of each registered unit and writes one
JSON file. `AIHC_TICKY` names the file. Without the variable, the file is the
program name with `.ticky.json` added, as for `AIHC_PROFILE`.

```json
{
  "version": 1,
  "capabilities": 12,
  "globals": {"apply_exact 1": 81234567, "eval_thunk_update": 4567890},
  "functions": [
    {
      "name": "aihc:Aihc.Fc.Simplify:$wsimplify",
      "origin": "aihc:Aihc.Fc.Simplify:simplify",
      "entries": 1234567,
      "unknown_calls": 23456,
      "apply_misses": 120,
      "evals": 345678,
      "evals_entered": 4567,
      "sites": [
        {"info": "C containers:Data.Map.Internal:Bin", "objects": 456789, "bytes": 21925872}
      ]
    }
  ]
}
```

The `origin` field names the Haskell binding of a GRIN function. The CPS
pass knows the function of each continuation. Make it record that function,
and give it to the lowering. Do not get the origin from the text of a
continuation name.

### 7.2 Self check

The bytes of all sites plus `rts_alloc` bytes must equal the allocated bytes
of `AIHC_RTS_STATS`. With `--ticky=local`, the difference is the allocation
of the dependencies. The report tool prints this difference. A difference in
a full ticky build is a missing counter.

### 7.3 Report tool

Add `aihc-dev ticky`:

- `aihc-dev ticky <file>` prints the top functions by a column (`--sort alloc`,
  `--sort entries`, `--sort unknown_calls`, or `--sort evals_entered`).
- `--by origin` adds the continuations to their binding.
- `--by info` gives the old `--profile-allocations` view.
- `aihc-dev ticky-diff <a> <b>` prints the functions with the largest
  change between two files. `just bench-compare` can call it, so that each
  optimization PR can name the functions that it changed.

A diff needs the same name for the same function in the two builds. If a
GRIN name holds a unique that changes between two compilers, `ticky-diff`
must use `origin` and the site info tables as the key. See section 10.

## 8. Cost

The target cost on the stage 2 local step at -N12:

- A maximum of two times the instructions of a normal build.
- The same GC count. The counters are not on the heap.
- The same speedup from -N1 to -N12 as a normal build. Shared counters
  prevent this. The rows of section 4.1 are for this target.

The PR of each step gives the instructions and the wall time with and
without the flag, on the local step.

## 9. Steps

Do each step in one PR.

1. Runtime and flag: the counter rows, the `ticky_index` and
   `ticky_globals` capability fields, the registration, the JSON writer, the
   `--ticky` flag, and the store key. Only `entries`.
2. Allocation sites: the site counters and the self check.
3. Calls and evaluations: `unknown_calls`, `apply_misses`, `evals`,
   `evals_entered`, and the global counters of the helpers. The ticky helper
   symbols.
4. Runtime counters: `apply_slow`, `rts_alloc`, `updates`,
   `heap_checks_failed`.
5. `aihc-dev ticky` and `aihc-dev ticky-diff`. A "Ticky counters" section in
   `docs/native-runtime-objects.md`.
6. `--ticky=local`.
7. `--profile-allocations` from the ticky counters, and removal of the old
   counters.

### Tests

Obey the test rules in `AGENTS.md`. Each test must name its defect.

- A small golden fixture in the existing Lir lowering harness, beside
  `profile-allocations.yaml`. Defect: a lowering path without its counter.
- One program in the native runtime tests
  (`bin/aihc/compiler/native/test/Test/Native/Runtime.hs`). Four threads at
  `-N4` call a known function a known number of times and allocate a known
  number of cons cells. The test compares the exact counts. Defect: lost
  counts between capabilities. The present allocation counters fail this
  test.
- The self check of section 7.2 on the same program. Defect: an allocation
  path without a counter.
- No timing test. Give the cost numbers in the PR.

## 10. Open questions

- Do GRIN function names stay the same between two compilers for the same
  source? If not, `ticky-diff` must use `origin` only. Measure this on two
  stage 2 builds before step 5.
- Is 64 rows enough for the Linux build servers? If not, make the row count
  a value of the flag and of the store key.
- Must the per-function `evals` counter stay? It is on the hot path of each
  WHNF test. If step 3 shows a large cost, count only `evals_entered`.
- Do we want counters for each call site, not for each function? GHC does
  not have them. Add them only if a session needs them.
