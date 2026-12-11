# Info table provenance design

This page gives the design of info table provenance (IPE) in AIHC.
IPE is a table that gives the source of each [info table](info-tables.md).
The source is the binding, the module, the package, the file, and the span that made the table.

GHC has the same feature with the flag `-finfo-table-map`.
The section "Observability to port from GHC" in `docs/optimization-practices.md` gives it priority 2.

All of this page is a plan.
The compiler does not make the table now.
The [stages](#stages) give the order of the work.

## Goals

The table must answer these questions:

- Which source binding made the code of this object?
  The heap census by info table (`-hi`) asks this for each table in the census.
- Where in the source is this object from?
  `GHC.InfoProv.whereFrom` asks this for one value.
- Which source binding does this continuation frame return to?
  An eventlog tool asks this when it reads the frames of a stack.

The table must obey these rules:

- The table does not change the code.
  A build with the table and a build without it have the same GRIN program and the same machine code.
  Only the data of the object is different.
- The table does not change an info table.
  The layout in [Info tables](info-tables.md) stays the same.
- Each unit gives its own table.
  A unit does not need a whole-program build to give a table.
- The table works with each backend: AMD64, ARM64, LLVM, and WebAssembly.
- The table works at `-N12` on the full local step of the self-compile.
- A table entry never contains a span that the compiler guessed.
  If the compiler does not know the span, the entry has no span.

## Current state

| Item | State |
| --- | --- |
| Source spans | The parser and the resolver keep spans. FC desugaring removes them: `dsDecl` in `Aihc.Fc.Desugar` peels `DeclSourceSpan`. Thus FC, GRIN, and Lir have no spans. |
| Module and package | Each FC `Name` has its package and module (`OriginTop`). Each GRIN function name has them too: `grinNameScope` reads them. |
| Continuations | CPS conversion gives a continuation the name of its function with `_cont`. `costCentreFunction` in `Aihc.Lir.Lower` maps the continuation back to its function. |
| Per-unit data | `--profile`, `--ticky`, and `--profile-allocations` each put a table in the data of each unit. Each table is internal to its unit. The code of the unit registers the table at its first use. |
| Heap census by info table | `+RTS -hi` gives one band for each info table (`aihc_heap_profile.c`). With `--profile`, a band has the name of the function or constructor, from the cost-centre descriptor after the byte fields of the table. Without `--profile`, a band has only the object kind and the address of the table. |
| Function names in an object | `--debug-symbols` gives each private function a symbol, for `perf` and `sample`. IPE is not necessary for names. |
| `whereFrom` | `core-libs/aihc-base/src/GHC/InfoProv.hs` always gives `Nothing`. |
| Eventlog | `aihc_eventlog.c` writes the GHC format. It does not write IPE events. |

## The provenance record

Each record describes one info table.
It has these fields:

| Field | Content | Example |
| --- | --- | --- |
| `info` | The address of the info table. | |
| `name` | The source binding. For a constructor table, the constructor. | `step` |
| `label` | The GRIN function, if it is not the same as `name`. | `step_cont2` |
| `kind` | The kind of object. | `thunk` |
| `module` | The module of the source binding. | `Main` |
| `package` | The package of the source binding. | `exe` |
| `file` | The source file, relative to the root of the package. | `app/Main.hs` |
| `span` | The start line, the start column, the end line, and the end column. All four are zero if the compiler does not know the span. | `12:5-12:40` |

The `kind` field has one of these values.
Each value has a closure type of GHC, for `InfoProv.ipDesc`.

| `kind` | AIHC object | GHC closure type |
| --- | --- | --- |
| `function` | A closure that requires arguments | `FUN` |
| `partial` | A partial application or a partial constructor | `PAP` |
| `thunk` | A thunk | `THUNK` |
| `constructor` | A saturated constructor node | `CONSTR` |
| `frame` | A continuation frame | `RET_SMALL` |

### Which tables get a record

- Each table of a function object, at each application stage.
  All stages of one function have the same source.
- Each thunk table.
- Each continuation frame table.
  The `name` is the source binding of the function that the frame returns to.
  The `label` is the continuation.
- Each constructor table, in the unit that defines the constructor.
  The constructor tables have `Export` linkage, so only that unit emits them.
- The tables of the runtime (`rts.lir` and the C files) get no record.
  `whereFrom` gives `Nothing` for these objects.

## Where the spans come from

The [component boundaries](pipeline/index.md#boundaries) decide where each fact comes from.
Desugaring is the domain of the FC modules.
Thus, FC desugaring records the spans.
GRIN and Lir only copy them.
GRIN must not reconstruct a span from a name.

### FC

The surface AST already has a span on each binder `Name`.
FC desugaring copies that span into the FC program.

Put the span in these places:

- In `ValDecl`, as a new field.
  This gives the span of each top-level binding.
- In each `let` binding and each lambda of an FC `Expr`.
  A `let` binding makes a thunk or a closure.
  A lambda makes a closure.

Do not put the span on each variable.
That makes each FC term larger for no gain.
Do not add a separate tick node to `Expr`, as GHC does with source notes.
Each pass must then look through the tick node to match an expression.

The span must not change the result of a comparison of two terms.
CSE and `Aihc.Fc.Equivalence` compare terms.
A derived `Eq` instance compares each field.
Thus, give the span a type whose `Eq` and `Ord` instances make all spans equal.
If this is not possible, change the comparisons so that they ignore the span.

### FC passes

Each FC pass that makes a binding must give it a span.
Use these rules:

| Binding | Span |
| --- | --- |
| A binding that the source declares | The span of its binder. |
| A worker or a wrapper (`Aihc.Fc.WorkerWrapper`) | The span of the original binding. |
| A specialisation (`Specialise`, `SuperSpecialise`, `CallPattern`) | The span of the original binding. |
| A binding that full laziness floats out (`FullLaziness`) | The span of the expression that it floats. |
| An inlined body (`Inline`) | The span that the body had in its own module. |
| A binding that CSE keeps | The span of the binding that CSE keeps. |
| An instance method or a derived method | The span of the instance declaration or the `deriving` clause. |
| A dictionary or another binding with no source | No span. |

An inlined body can come from a different module.
Thus, a span also has its file and its package.
The FC interface (`Aihc.Fc.Interface` and `Aihc.Fc.Binary`) stores the spans of each unfolding.
This change increases the version of the interface format.

### GRIN

Add one field to `GrinFunction`: its origin.
The origin is the source binding, its module, its package, its file, and its span.

- The conversion from FC to GRIN (`Aihc.Grin.Lower`) sets the origin of each function.
  A function of a top-level value gets the span of its `ValDecl`.
  A function of a thunk or a closure gets the span of its `let` binding or its lambda.
- CPS conversion (`Aihc.Grin.Cps`) gives each continuation the origin of its function.
  Then, `costCentreFunction` does not need to parse the name of a continuation.
- Each GRIN pass that copies or merges a function keeps its origin.
- The GRIN printer shows the origin only with an option.
  Thus, the GRIN snapshot tests do not change.

## The table of a unit

The Lir lowering makes the table of a unit.
It already emits each info table in `lowerInfo`.
The new field `infoOrigin` of `RuntimeInfo` gives the origin of the table.

The table has this layout in C:

```c
typedef struct AihcIpeEntry {
  const AihcInfo *info;
  /* Offsets in the strings of the table. */
  uint32_t name;
  uint32_t label;
  uint32_t module;
  uint32_t package;
  uint32_t file;
  uint32_t start_line;
  uint16_t start_column;
  uint16_t end_column;
  uint32_t end_line;
  uint8_t kind;
} AihcIpeEntry;

typedef struct AihcIpeTable {
  uint64_t magic;
  uint64_t count;
  const AihcIpeEntry *entries;
  const char *strings;
} AihcIpeTable;
```

The strings of a unit are in one block.
Each string is in the block one time, also when many entries use it.
A merged program at `-O2` has many modules in one unit, so this removes many copies.

The `info` field needs a relocation in a position-independent executable.
That is one dynamic relocation for each entry.
If Lir can store the difference of two symbols, use a 32-bit offset from the entry to the info table.
Then the table has no relocations.
Measure the two forms before you select one.

## How the runtime finds the tables

The ticky and allocation tables register at their first count.
An IPE table has no such event.
`whereFrom` can ask about a table of a unit that has not run.

Thus, the link step gives the runtime a list of the tables.
`aihc build` knows each unit of the executable when it links.
It makes one small data item, `aihc_ipe_units`, with the address of the table of each unit and a null at the end.
The table of each unit has a global symbol with the identity of the unit in its name.
A build with `--lto` has one unit, and thus one table.

A linker section with start and stop symbols is an alternative.
ELF, Mach-O, and WebAssembly each do this differently.
The list from the link step works the same on each backend.

## The runtime

A new file `aihc_ipe.c` has the lookup.

- At the first lookup, it reads each table in `aihc_ipe_units`.
  It makes one array of the entries, in the order of the `info` address.
  A lock makes sure that only one thread makes the array.
- A lookup is a binary search in that array.
- A lookup of an address that is not in the array gives null.

These parts of the runtime use the lookup:

| User | Change |
| --- | --- |
| `whereFrom` | A new primitive operation reads the header of the value and does the lookup. `GHC.InfoProv.whereFrom` makes an `InfoProv` from the result. |
| Eventlog | At the start of the eventlog, the runtime writes one `EVENT_IPE` event for each entry. This is the GHC event format, so eventlog2html can name the bands of a heap profile. |
| Heap census by info table (`-hi`) | When a table has no cost-centre descriptor, `aihc_heap_profile_info_name` uses the record. Thus `-hi` gives names without `--profile`. The band name also gets the file and the line, as in GHC. |
| Cost-centre profile | The report can give the file and the line of each cost centre. |

## The option

The option is `--info-table-map`, as in GHC.
`aihc build`, `aihc test`, and `aihc install` have it.
The option is part of the identity of a store entry, as `debug-symbols` is.
Thus, the store keeps a build with the table and a build without it.

The table is off by default.
It makes the data of each unit larger.
The PR of stage 2 must give the increase in executable size for the self-compile.

## Tests

Each test must fail before its stage.
Each test is a program that the existing native program tests compile and run.
A defect in the table is only visible at run time.
Thus, these are end-to-end tests.

| Stage | Program | Defect that it finds |
| --- | --- | --- |
| 2 | Call `whereFrom` on a top-level closure and on a thunk. Print `ipName`, `ipMod`, and `ipDesc`. | The table is missing, or it names the wrong binding. |
| 3 | Also print `ipSrcFile` and `ipSrcSpan` of a top-level closure. | The span is missing after desugaring. |
| 4 | Make a thunk in an inner `let` that full laziness floats out at `-O1`. Print its line. | A pass loses the span of the binding that it makes. |
| 5 | Run with `+RTS -l` and read the IPE events of the eventlog. | The eventlog does not contain the records. |

Do not assert on the layout of the table.
Do not add a test that the code is the same with and without the option.
The GRIN and machine code do not have access to the table, so the types prove this.

## Stages

1. **This design.**
2. **A table without spans.**
   Change only the Lir lowering, the link step, and the runtime.
   The names, modules, and packages come from the GRIN names, as for the cost centres.
   Make `whereFrom` give `ipName`, `ipMod`, `ipUnitId`, and `ipDesc`.
   Make `-hi` use the record when a table has no cost-centre descriptor.
   Then `-hi` gives names without `--profile`.
3. **Spans of top-level bindings.**
   Add the span to `ValDecl` and the origin to `GrinFunction`.
   A thunk or a closure gets the span of its top-level binding.
4. **Spans of `let` bindings and lambdas.**
   Add the spans to FC `Expr`, and apply the rules in [FC passes](#fc-passes).
   This is the largest stage.
   Give the change in compile time and allocation of the self-compile in the PR.
5. **The other users.**
   Write the IPE events into the eventlog.
   Add the file and the line to the `-hi` band names and to the cost-centre report.

## Open questions

- How many info tables does the self-compile have?
  The answer gives the size of the table.
- Can Lir store the difference of two symbols on each backend?
  The answer selects the form of the `info` field.
- Must the span of an inlined body be the span of the call site or of the body?
  GHC gives the span of the body.
  This design does the same.
