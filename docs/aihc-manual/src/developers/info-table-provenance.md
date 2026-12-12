# Info table provenance design

This page gives the design of info table provenance (IPE) in AIHC.
IPE is a table that gives the source of each [info table](info-tables.md).
The source is the binding, the module, the package, the file, and the span that made the table.

GHC has the same feature with the flag `-finfo-table-map`.
The section "Observability to port from GHC" in `docs/optimization-practices.md` gives it priority 2.

The [stages](#stages) give the order of the work.
Stages 1, 2, 3, 4, and most of stage 5 are done.
The option is `--info-table-map` of `aihc build`.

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

## State before the work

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
| `module` | The module of the source binding. | `Main` |
| `package` | The package of the source binding. | `exe` |
| `file` | The source file, relative to the root of the package. | `app/Main.hs` |
| `span` | The start line, the start column, the end line, and the end column. All four are zero if the compiler does not know the span. | `12:5-12:40` |

The record has no field for the kind of object.
The info table already has the object kind and the frame kind.
The runtime reads them, and it gives the closure type of GHC for `InfoProv.ipDesc` and for the eventlog:

| AIHC object | GHC closure type |
| --- | --- |
| A closure that requires arguments | `FUN` (8) |
| A partial application or a partial constructor | `PAP` (25) |
| A thunk | `THUNK` (15) |
| A saturated constructor node | `CONSTR` (1) |
| A continuation frame | `RET_SMALL` (30) |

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

The surface AST already has a span on each declaration and each binder.
FC desugaring copies the spans into the FC program.

Stage 3 puts the spans of the top-level bindings and the constructors in a side table of the FC program.
The table is `programLocations :: Map Name SourceLocation`.
`sourceLocations` in `Aihc.Fc.Desugar` fills it from the declarations of the type-checked module.
The location of a function covers all of its equations.
The type checker gives a function declaration only the span of its name, so the spans come from the equations (`matchSourceSpan`).
A binding with no arguments, such as `main = body`, gets the span from its name to the end of its right-hand side.
A side table does not change `ValDecl`, so no pass must copy a new field.
It also does not change the comparison of two terms.

The file of a location is the path of the module below its source directory, for example `Data/List.hs`.
Thus the output of a build does not depend on the directory of the build.

The text format of FC does not show the locations, so the FC snapshot tests do not change.
The binary format (`Aihc.Fc.Binary`) stores them.
`mergePrograms` makes the union of the tables.

Stage 4 puts a span in each `let` binding and each lambda of an FC `Expr`.
A `let` binding makes a thunk or a closure.
A lambda makes a closure.

A side table does not work for local names.
`Aihc.Fc.Tidy` changes the unique of a local name after each pass.
Two top-level bindings can also use the same local name.
Thus the span is on the FC `Binder`, in the field `binderSource :: SourceNote`.

- The constructor is `BinderWith`.
  The pattern synonym `Binder name type` makes a binder without a span, and it matches each binder.
  Thus a pass that makes a new binder gives it no span.
- A record update, such as `binder {binderName = name}`, keeps the span.
  Tidy, `Aihc.Fc.Share`, and the renaming of the simplifier use a record update.
- The `Eq` and `Ord` instances of `SourceNote` make all spans equal.
  Thus a span does not change the result of a comparison of two terms.
  CSE and `Aihc.Fc.Equivalence` compare terms.
- The `Show` instance of `Binder` does not show the span, and the text format does not show it.
  Thus the FC snapshot tests do not change.
- The binary format stores the span of each binder, and its version is 7.
  Thus an unfolding in an interface keeps its spans.

Desugaring (`Aihc.Fc.Desugar.Value`) gives the spans:

- A local function gets the span of all of its equations.
- A local binding with no arguments gets the span from its binder to the end of its right-hand side.
- A local pattern binding gives the span of its right-hand side to the binder of that right-hand side.
- A lambda gets the span of the lambda expression, on its first value binder.
  This also applies to `\case` and `\cases`.

The span is not on each variable.
That makes each FC term larger for no gain.
There is no separate tick node in `Expr`, as GHC has for source notes.
Each pass must then look through the tick node to match an expression.

### FC passes

Each FC pass that makes a binding must give it a span.
Use these rules:

| Binding | Span |
| --- | --- |
| A binding that the source declares | The span of its binder. |
| A worker or a wrapper (`Aihc.Fc.WorkerWrapper`) | The span of the original binding. |
| A top-level specialisation (`specialiseTopProgram`, `SuperSpecialise`) | The span of the original binding. |
| A local specialisation (`specialiseProgram`, `SuperSpecialise`, `CallPattern`) | No span. A thunk or a closure in it gets the span around it. |
| A binding that full laziness floats out (`FullLaziness`) | The span of the innermost `let` binding or lambda around the expression that it floats. Without one, the span of the top-level binding. |
| An inlined body (`Inline`) | The span that the body had in its own module. |
| A binding that CSE keeps | The span of the binding that CSE keeps. |
| A dictionary or another binding with no source | No span. |

`inheritLocations` in `Aihc.Fc.Syntax` gives each top-level copy the location of its original.

An inlined body can come from a different module.
Thus, a location has its file.
The binary format stores the spans of the binders of each unfolding.
The package of an inlined span is not in the location.

### GRIN

`GrinProgram` has a side table too: `grinSourceLocations`.
It gives the location of each function by its name, and of each constructor by its tag.

- The conversion from FC to GRIN (`Aihc.Grin.Lower`) fills the table.
  The field `lowerSource` of its environment holds the span of the innermost `let` binding or lambda that it lowers.
  The right-hand side of a binding gets the span of the binding, but the body of the `let` does not.
  A thunk, a closure, or a lifted local function gets that span.
  Without that span, a function gets the location of its top-level value.
- CPS conversion and the GC lowering keep the table, because they change the program with a record update.
- A continuation has no entry.
  The Lir lowering maps it to its function with `costCentreFunction`.
- The GRIN text format does not show the table.
  Thus, the GRIN snapshot tests do not change.

## The table of a unit

The Lir lowering makes the table of a unit in `lowerInfoSources`.
It already emits each info table in `lowerInfo`.
The new field `infoSource` of `RuntimeInfo` gives the source of the table.
Only a library unit gets a table.
The entry unit has only runtime code.

The table has this layout in C (`aihc_runtime_internal.h`):

```c
typedef struct AihcInfoSourceEntry {
  const AihcInfo *info;
  /* Offsets in the strings of the table. Offset zero is the empty text. */
  uint32_t name;
  uint32_t label;
  uint32_t module;
  uint32_t package;
  uint32_t file;
  /* Zero if the compiler does not know the span. */
  uint32_t start_line;
  uint32_t end_line;
  uint16_t start_column;
  uint16_t end_column;
} AihcInfoSourceEntry; /* 40 bytes */

typedef struct AihcInfoSources {
  uint64_t magic; /* AIHC_INFO_SOURCES_MAGIC */
  uint64_t count;
  const char *strings;
  AihcInfoSourceEntry entries[];
} AihcInfoSources;
```

The entries follow the header, so the header needs no pointer to them.
An empty label means that the label is the same as the name.

The strings of a unit are in one block.
Each string is in the block one time, also when many entries use it.
A merged program at `-O2` has many modules in one unit, so this removes many copies.

The `info` field is a pointer.
In a position-independent executable, that is one dynamic relocation for each entry.
Lir has no difference of two symbols, so a 32-bit offset is not possible now.

## How the runtime finds the tables

The ticky and allocation tables register at their first count.
An IPE table has no such event.
`whereFrom` can ask about a table of a unit that has not run.

A list from the link step does not work.
The link uses static archives.
A list that names the table of each unit pulls in each archive member, also the members that the program does not use.

Thus, each unit puts the address of its table in a registry section.
The new Lir item `info_sources SYMBOL` emits this address.
The linker collects the addresses of all units into one array.
The table of a unit stays internal to the unit.

| Backend | Section | How the runtime finds it |
| --- | --- | --- |
| AMD64 and ARM64 on ELF | `aihc_info_sources`, with `SHF_GNU_RETAIN` | `__start_aihc_info_sources` and `__stop_aihc_info_sources` |
| ARM64 on Mach-O | `__DATA,__aihc_info_src`, with `no_dead_strip` | `section$start$__DATA$__aihc_info_src` and `section$end$__DATA$__aihc_info_src` |
| LLVM | The same section, from the `section` attribute, and `@llvm.used` | The same symbols |
| WebAssembly | None | The CLI refuses `--info-table-map` |

The runtime also puts a null address in the section.
Thus the section exists also when no unit has a table.

The link removes unused sections (`--gc-sections`).
GNU ld keeps a section that a start or stop symbol names, but LLD does not.
Thus the ELF link gives `-z nostart-stop-gc`.
The null address of the runtime also has the `retain` attribute.

A top-level binding that an FC pass makes for a constant has no location.
For example, constant lifting at `-O1` can move `Pair 1 2` into a new top-level value.
The record of that value has its name and module, but no file and no span.

## The runtime

The file `aihc_info_sources.c` has the lookup.

- At the first lookup, it reads each table in the registry section.
  It ignores a null address and a table with the wrong magic word.
  It makes one array of the entries, in the order of the `info` address.
  A lock makes sure that only one thread makes the array.
- A lookup is a binary search in that array.
- A lookup of an address that is not in the array gives null.

These parts of the runtime use the lookup:

| User | Change |
| --- | --- |
| `whereFrom` | The primitive operation `aihcInfoSource#` calls `aihc_info_source_of`. It reads the header of the value, follows an indirection, and does the lookup. A primitive is necessary: a boxed `Ptr` to the object is an allocation, and a GC can move the object before the lookup. `GHC.InfoProv.whereFrom` reads the texts of the record with C calls. `ipName` is the name, `ipLabel` is the label, `ipUnitId` is the package, and `ipTyDesc` is empty. |
| Eventlog | At the start of the eventlog, the runtime writes one `EVENT_IPE` (169) event for each entry. This is the GHC event format, so eventlog2html can name the bands of a heap profile. The closure description is the GHC closure type as a decimal number. The source location is `file:span`. |
| Heap census by info table (`-hi`) | When a table has no cost-centre descriptor, `aihc_heap_profile_info_name` uses the record. Thus `-hi` gives names without `--profile`. When the span is known, the band name also gets `@file:span`. |
| Cost-centre profile | Not done. The report can give the file and the line of each cost centre. |

## The option

The option is `--info-table-map`, as in GHC.
`aihc build` has it.
The option is part of the identity of a store entry, as `debug-symbols` is.
Thus, the store keeps a build with the table and a build without it.
`aihc test` and `aihc install` do not have the option now.

The table is off by default.
It makes the data of each unit larger.
The PR of stage 2 must give the increase in executable size for the self-compile.

## Tests

Each test must fail before its stage.
Each test is a program that the existing native program tests or CLI tests compile and run.
A defect in the table is only visible at run time.
Thus, these are end-to-end tests.

| Stage | Program | Defect that it finds |
| --- | --- | --- |
| 2, 3, and 5 | `infoTableMapEventlogTest` in the Lir native suite. It compiles a GRIN program with the table and one source location, runs it with `+RTS -l`, and finds the IPE events of a constructor and of a continuation frame in the eventlog. | The table is missing, the runtime does not find it, it names the wrong binding, or Lir loses the span. |
| 2 and 3 | `test_buildInfoTableMap` in the CLI suite. It builds a package with `--info-table-map` and prints `whereFrom` of a function with two equations and of a constructor. | `whereFrom` gives nothing, or desugaring loses the file or the span. |
| 4 | `test_buildInfoTableMap` also prints `whereFrom` of a closure of a local function and of a closure of a lambda. | Desugaring or GRIN lowering loses the span of a local binding or a lambda. |

Do not assert on the layout of the table.
Do not add a test that the code is the same with and without the option.
The GRIN and machine code do not have access to the table, so the types prove this.

## Stages

1. **This design.** Done.
2. **A table without spans.** Done.
   Change only the Lir lowering, the object writers, and the runtime.
   The names, modules, and packages come from the GRIN names, as for the cost centres.
   Make `whereFrom` give `ipName`, `ipMod`, `ipUnitId`, and `ipDesc`.
   Make `-hi` use the record when a table has no cost-centre descriptor.
   Then `-hi` gives names without `--profile`.
3. **Spans of top-level bindings.** Done.
   Add the side tables to the FC program and the GRIN program.
   A thunk or a closure gets the span of its top-level binding.
4. **Spans of `let` bindings and lambdas.** Done.
   Add the spans to FC `Expr`, and apply the rules in [FC passes](#fc-passes).
   This is the largest stage.
   Give the change in compile time and allocation of the self-compile in the PR.
5. **The other users.** Done, but not the cost-centre report.
   Write the IPE events into the eventlog.
   Add the file and the line to the `-hi` band names and to the cost-centre report.

## Open questions

- How many info tables does the self-compile have?
  The answer gives the size of the table.
- Can Lir store the difference of two symbols on each backend?
  If it can, a 32-bit offset can replace the pointer in the `info` field.
- Must the span of an inlined body be the span of the call site or of the body?
  GHC gives the span of the body.
  This design does the same.
