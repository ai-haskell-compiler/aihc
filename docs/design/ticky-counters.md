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
`bin/aihc/compiler/lir/src/Aihc/Lir/Lower/Instrument.hs`. Each unit has a table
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

Each unit has one table in its internal data, `aihc_ticky_table`
(`AihcTickyTable` in `aihc_runtime.h`). The table gives the number of counters,
the name of each, and `row_bytes`, the bytes of one counter row. A row holds
all counters of the unit. `row_bytes` is a multiple of 128, because the Apple
M-series cache line is 128 bytes. Thus two capabilities never write the same
cache line.

```text
rows of a unit with K counters, from aihc_ticky_register:
  row 0 (capability 0): counter 0 .. counter K-1, padding to 128 bytes
  row 1 (capability 1): counter 0 .. counter K-1, padding to 128 bytes
  ...
  row N-1
```

The address of counter `k` is:

```text
table->counts + capability->index * table->row_bytes + 8 * k
```

The `index` field of the capability is at ten pointer words plus 16 bytes, an
offset that the lowering knows (`capabilityIndexOffset`). The capability is in
a register (`contextBase`). Thus one count is three loads (the rows, the index,
and `row_bytes`), a multiply, an address add, and a load, an add, and a store.

Each count is a plain load, add, and store. It needs no atomic operation,
because only one OS thread runs a capability at a time. A Haskell thread can
move to a different capability between two counts. That does not change the
sum of the rows.

### 4.2 Rows from the runtime

The runtime allocates the rows when a unit registers its table. The number of
rows is the capability count at the first registration. A later change of the
capability count cannot go above it: the runtime stops with a message.

We did not put the rows in the zero-initialized data of the unit. The native
backend writes zero data into the object file, so rows for 64 capabilities
would make a large executable. The lowering also cannot use a constant
`row_bytes`: it streams each function to the backend before it knows the
number of counters of the unit. Thus the code loads `row_bytes` from the
table.

### 4.3 Registration

The table has no rows before the registration. Only the entry counter of a
function does the registration check: if the table has no rows, a cold block
calls `aihc_ticky_register`, and the result is the rows. Each other counter is
in a function that already counted its entry, so it needs no check.

The count comes after the stack allocations of the entry block, because a
backend needs each stack allocation in the entry block.

A failed heap check at the start of a function runs the function again from
its entry after the collection (the replay of `HelperCollectReplay`). The
cold block of that heap check subtracts one from the entry counter, so a
replay does not count one entry two times.

`Grin.mergeIdenticalFunctions` runs in a ticky build, as in a normal build.
Two identical functions then have one counter, with the name of the function
that stays.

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
dependencies. Add `ticky` to the store key in `Aihc.Cli.Install.Types`, beside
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
  "rows": 12,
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

`aihc-dev ticky-diff` is in AIHC (module `Aihc.Dev.Ticky`). It reads each
integer field of a function as a counter, and `--counter` selects the
column to compare and to sort by. It has `--top`, `--prefix`, `--markdown`,
and `--unmatched`.

A diff needs the same name for the same function in the two builds. The
GRIN names hold creation numbers: the `_N` of `claimFunctionName`, the
`$N` of floated values, constants and dictionaries, the `_unboxedN` of
unboxed copies, and the unique of a super-specialised copy. A small change
of the optimizer changes these numbers. Thus `ticky-diff` joins the rows in
two levels. First, it joins the exact names. Then it removes the creation
numbers to make a key, and it groups the names of each report by key. When
the names of a key are not the same in the two reports, one row gives the
sum of the key, because the numbers do not tell which function is which.
The origin digest `$x<hex>` stays in the key. A key in only one report is
unmatched, and one line for each report gives the sum of the unmatched rows.

The key is a name that the tool makes from text. When the compiler records
`origin`, `ticky-diff` must use `origin` and the site info tables as the
key. See section 10.

## 8. Cost

The target cost on the stage 2 local step at -N12:

- A maximum of two times the instructions of a normal build.
- The same GC count. The counters are not on the heap.
- The same speedup from -N1 to -N12 as a normal build. Shared counters
  prevent this. The rows of section 4.1 are for this target.

The PR of each step gives the instructions and the wall time with and
without the flag, on the local step.

## 9. Steps

Do each step in one PR. Each PR removes its step from this list.

The runtime part, the `--ticky` flag, the store key, and the `entries`
counters are in AIHC.

1. Allocation sites: the site counters and the self check.
2. Calls and evaluations: `unknown_calls`, `apply_misses`, `evals`,
   `evals_entered`, the `ticky_globals` capability field, and the global
   counters of the helpers. The ticky helper symbols.
3. Runtime counters: `apply_slow`, `rts_alloc`, `updates`,
   `heap_checks_failed`.
4. `aihc-dev ticky`. `aihc-dev ticky-diff` is in AIHC with the `entries`
   column and the key without creation numbers (section 7.3). These parts
   stay: the `origin` key when the compiler records `origin`, the columns of
   steps 1 to 3 in the diff, and a call from `just bench-compare`.
5. `--ticky=local`.
6. `--profile-allocations` from the ticky counters, and removal of the old
   counters.

### Tests

Obey the test rules in `AGENTS.md`. Each test must name its defect.

- Each step adds its counters to the Lir fixture
  `bin/aihc/compiler/lir/test/Test/Fixtures/lir/golden/ticky.yaml`, or adds a
  small fixture beside it. Defect: a lowering path without its counter.
- The runtime test `tickyReportTest` in
  `bin/aihc/compiler/native/test/Test/Native/Runtime.hs` checks the rows and
  the report. Each change of the JSON format changes it.
- The self check of section 7.2 needs a test in step 1. Defect: an
  allocation path without a counter.
- No fixture harness links a program with the generated entry. Thus check
  the exact counts of a threaded program by hand in each PR: compare the
  file at `-N1` and at `-N4`.
- No timing test. Give the cost numbers in the PR.

## 10. Open questions

- Do GRIN function names stay the same between two compilers for the same
  source? If not, `ticky-diff` must use `origin` only. Measure this on two
  stage 2 builds before step 5.
- Must the per-function `evals` counter stay? It is on the hot path of each
  WHNF test. If step 3 shows a large cost, count only `evals_entered`.
- Do we want counters for each call site, not for each function? GHC does
  not have them. Add them only if a session needs them.
