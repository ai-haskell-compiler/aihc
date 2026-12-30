# Lir

Lir is the low-level intermediate language of AIHC. It sits between GC-GRIN and
the machine backends. The intended pipeline is:

```text
Haskell -> System FC -> GRIN -> CPS-GRIN -> GC-GRIN -> Lir -> AMD64 / ARM64 / WebAssembly / LLVM
```

Lir has one purpose. It gives every backend the same simple input. The runtime
system is moving to Lir a unit at a time; the section "Runtime units" lists the
units that have moved. After the move, the optimizer sees one program without a
boundary between user code and runtime code.

This document is the specification. The implementation lives in
`bin/aihc/compiler/lir`. The specification and the implementation change
together.

Every target consumes Lir. The module `Aihc.Lir.Lower` lowers GC-GRIN to Lir.
The backends are `Aihc.Arm64.Lir` (Mach-O objects for Apple ARM64),
`Aihc.Amd64.Lir` (ELF objects for Linux AMD64), `Aihc.Llvm.Lir` (textual
LLVM IR), and `Aihc.Wasm.Lir` (WebAssembly assembly for WASI P3). The module
`Aihc.Cli.Backend` selects the backend of a target for `aihc install` and
`aihc build`. The sections "Lowering from GC-GRIN" and "Backends" describe
them.

`aihc build --keep-lir` writes the Lir of each module of the executable to
`<Module>.o.lir` beside its object, whatever the target. On `apple-arm64`
and `linux-amd64` that text is also what `--keep-native` keeps, because
their backends write the object themselves and produce no other source.

## Design rules

- Lir is a control-flow graph in static single assignment form.
- Blocks have parameters. Lir has no phi instructions.
- Every operation has a defined result. Lir has no undefined behavior. An
  operation that has no valid result traps.
- Lir has no garbage collector and no exception handler. GRIN makes both
  explicit before it produces Lir.
- Lir has no hidden state. Runtime registers are declared globals.
- The text format and the in-memory representation carry the same information.
  The pretty-printer and the parser round-trip every module.

## Lexical structure

A `;` starts a comment. The comment ends at the end of the line. White space and
comments separate tokens. Layout has no meaning.

Names have three forms:

| Form | Example | Meaning |
| --- | --- | --- |
| `%name` | `%acc` | A value inside a function |
| `@name` | `@sum` | A symbol: a function, a global, or a data object |
| `name` | `loop` | A block label inside a function |

A bare name uses the characters `A-Z`, `a-z`, `0-9`, `_`, `.`, and `$`. A
quoted name is a string literal after the sigil, for example `@"Data.List\u{0}map"`.
A quoted name can contain every character.

A string literal is enclosed in double quotes. The escapes are `\\`, `\"`, `\n`,
`\r`, `\t`, `\0`, `\xHH` with two hexadecimal digits, and `\u{H...}` with one
to six hexadecimal digits. In a name or a trap message, `\xHH` is the character
with that code. In a `bytes` field, `\xHH` is one byte and every other
character contributes its UTF-8 encoding. The pretty-printer emits a bare name
when the name permits it. Otherwise it emits a quoted name. A bare label also
starts with a letter or an underscore, so a label is never confused with a
literal.

Integer literals are decimal with an optional sign. A character literal, for
example `'K'` or `'\n'`, is an integer literal whose value is the code point
of the character; it uses the escapes of a string literal plus `\'`, and
`\xHH` gives the byte value. The pretty-printer emits every integer in
decimal. Float literals contain a decimal point or an exponent, for example
`1.5` and `1.0e-3`. The literals
`inf`, `-inf`, and `nan` are also float literals. The literal `null` is the
`ptr` or the `code` value with address zero.

## Types

| Type | Meaning |
| --- | --- |
| `i1` | A boolean. The value is `0` or `1`. |
| `i8`, `i16`, `i32`, `i64` | An integer with the given number of bits. |
| `f32`, `f64` | An IEEE 754 binary float. |
| `ptr` | The address of data. Its size is the target word size. |
| `code` | The address of a function. Its size is the target word size. |

Integer types have no sign. Each operation names the sign it uses. The types
`i8` to `i64` are the integer types. The type `i1` is not an integer type. It
supports only the operations that this document lists for it.

The type `ptr` is opaque. Integer operations do not accept it. `ptr.to_int`
gives the address as an `i64`. On a 32-bit target the high 32 bits are zero.
`ptr.from_int` makes a pointer from an `i64`. On a 32-bit target it discards
the high 32 bits.

The type `code` is the type of a function symbol. A `code` value supports only
`eq`, `ne`, `select`, `load`, `store`, `call.indirect`, and `tailcall.indirect`.
No operation converts between `code` and another type, and no operation
computes a `code` value from an integer. This keeps `code` valid on targets
where a function address is not a memory address. On WebAssembly a `code` value
is an index into the function table.

A literal `n` fits a type `iN` when `n` is in the signed range or the unsigned
range of `iN`. A literal for `i1` is `0` or `1`. A literal for `ptr` is `null`
or the symbol of a data object. A literal for `code` is `null` or the symbol of
a function. A literal for `f32` or `f64` is a float literal or an integer
literal. A global has no address, so its symbol is not a literal.

## Module

A module is a sequence of items. Item order is not significant, except that the
pretty-printer preserves it.

```text
item ::= function | extern-function | global | data | extern-data | constant | include
```

Every symbol is defined or declared at most once in a module.

### Functions

```text
function ::= ("export" | "inline")? "func" symbol "(" parameters ")" results? cc? info? "{" block+ "}"
parameters ::= (value ":" type ("," value ":" type)*)?
results ::= "->" type | "->" "(" type ("," type)* ")"
cc ::= "cc" ("aihc" | "c")
info ::= "info" symbol
```

The default calling convention is `aihc`. The `aihc` convention permits every
arity and every result count. Tail calls are guaranteed. An `aihc` function
preserves no register: a call clobbers them all. The `c` convention is the
platform C convention. Use it for the host boundary. A function without
`export` is internal to the module.

The `info` clause names the info table of the code of a stack frame.
The AMD64 and AArch64 backends put the offset of that table before the code.
Refer to [Stack frames](#stack-frames).
The other backends do not use the clause.
The lowering does not write it for them.

The first block is the entry block. The entry block has no parameters and no
predecessors. The function parameters are visible in every block.

```text
extern-function ::= "extern" "func" symbol "(" (type ("," type)*)? ")" results? cc?
```

An extern function is defined in another module or in the host.

#### Inline functions

A function with `inline` in place of `export` has no symbol of its own.
`Aihc.Lir.Inline` splices its body into every call of it and then drops the
definition, so no backend sees one and no object holds code for one. Use it for
the operations a hand-written module repeats -- reading a header, reaching a
field of an info table -- which a call would otherwise obscure or cost.

The splice follows the control-flow graph, so the body may have any number of
blocks and any number of returns. A call in the middle of a block cuts the
block in two: the first half jumps into a renamed copy of the body, the entry
block of the copy takes the parameters of the function as block parameters, and
every `return` of the copy jumps to the second half, which takes the results of
the call as block parameters. A `tailcall` of an inline function needs no cut:
it jumps into the copy, whose returns stay returns.

An inline function has no address, so it is named only by `call @f(args)` and
`tailcall @f(args)`. The linter rejects every other mention of it: a `code`
literal, a `code` data field, and the callee of a `call.indirect`. It also
rejects the three shapes the splice cannot serve:

- recursion, direct or mutual, because the splice would not terminate;
- a `tailcall` or `tailcall.indirect` inside the body, because at a call site
  that is not itself a tail call it would return past the call site;
- the `c` calling convention, which describes an ABI that an inline function
  never reaches.

An inline function may call other inline functions, and a `stack.alloc` in its
body allocates in the frame of each caller it is spliced into.

A return of a constant jumps to the block after the call with that constant.
When that block only branches on the result, the jump goes straight to the
destination of the branch, so the constant needs no register and no test.

```text
inline func @info_table(%object: ptr) -> ptr {
entry:
  %header_word = load i64 [%object] align 8
  %info_word = and i64 %header_word, @AIHC_HEADER_INFO_MASK
  %header = ptr.from_int %info_word
  return %header
}
```

### Globals

```text
global ::= "global" symbol ":" type
```

A global is one mutable cell of the given type. `global.get` and `global.set`
are the only operations that access it. A global has no address. The initial
value of a global is zero.

### Data

```text
data ::= "export"? "data" "mut"? symbol "align" integer "=" "{" field ("," field)* "}"
field ::= int-type integer
        | float-type float
        | "word" integer
        | "ptr" symbol (("+" | "-") integer)?
        | "ptr" "null"
        | "code" symbol
        | "code" "null"
        | "bytes" string
        | "zero" integer
extern-data ::= "extern" "data" symbol
```

A data object is a sequence of bytes in memory with a fixed address. Its
alignment is a power of two. The fields are stored in order without padding.
Integers and floats are little-endian. A `ptr` field stores the address of a
data object plus an addend. The addend gives tagged headers a direct encoding.
A `code` field stores the address of a function. The fields `ptr null` and
`code null` store a word of zero bytes; unlike `zero`, their size follows the
target word size. A `word` field stores an integer in the target word size, so
one hand-written module describes a word-shaped record on a 64-bit and on a
32-bit target alike. Its value fits 32 bits, signed or unsigned, so no target
truncates it. A `bytes` field stores the UTF-8 encoding of the string. A
`zero` field stores the given number of zero bytes.

A data object without `mut` is read-only. A store to a read-only data object
traps.

### Constants

```text
constant ::= "const" symbol "=" expression
expression ::= product (("+" | "-") product)*
product ::= unary (("*" | "/" | "%") unary)*
unary ::= ("+" | "-") unary | scaled
scaled ::= atom ("word" | "words")?
atom ::= natural | character | symbol | "(" expression ")"
include ::= "include" string
```

A constant is a named integer. Like an integer literal, it has no type of its
own: the operation, the block parameter, or the data field that refers to it
gives the type, and the value has to fit that type. A reference to a constant
is its symbol, and it stands wherever an integer literal does. An operand
`@name` names a constant when the module defines one, and a data field
`i64 @name` or `word @name` stores its value. A switch label can also name a constant: `@TAG -> target`.
The linter checks duplicate labels after constant resolution.
A definition can combine byte terms and target-word terms, such as `const @AIHC_INFO_KIND_OFFSET = 5 words + 3`.
Constant expressions support `+`, `-`, `*`, `/`, `%`, unary signs, and parentheses.
Multiplication, division, and remainder have precedence over addition and subtraction.
Binary operators at the same precedence associate from left to right.
Division truncates toward zero. The remainder has the sign of the dividend.
Intermediate results use arbitrary-precision integers. The final value must fit its use.
The `word` or `words` suffix multiplies an atom by the target word size.
For example, `(2 + 3) words` has the same value as `5 words`.
A constant can refer to another constant, including a later definition or an included constant.
The linter rejects reference cycles, invalid references, and zero divisors, even in unused definitions.

Examples:

```text
const @SUM = 1 + 2 + 3
const @STRIDE = (2 + 3) words
const @FIELD = @STRIDE + 3
```

The target selects the word size before constant validation and resolution.
The interpreter and the default linter use eight-byte words.
A constant is not a data
object: it has no address, a `ptr` field cannot name it, and `ptr.to_int`
cannot take it.

An `include` item names a file whose items the module takes as its own: its
constants, and its functions, globals, and data objects too. The path is
relative to the directory of the file that holds the include. Including a
file is how several units become one module and so one object, which lets a
backend optimize across them and inline a call from one into another.

A file is expanded once however many times it is included. A unit of shared
constants therefore reaches a whole tree of units through one copy, and the
diamond that would otherwise define every one of those constants twice is
ordinary rather than an error. A chain of includes that returns to a file
already on it is still a cycle, and is rejected.

Merging whole files brings together declarations that were one per file, so
the expansion collapses them:

- identical `extern` declarations of a symbol become one;
- an `extern` declaration of a symbol the merged module defines is dropped in
  favour of the definition, which is how one unit calls a function of another
  unit it is merged with.

A declaration that disagrees with the definition is an error, not a silent
choice. Everything else the merge duplicates -- two definitions of one symbol
-- is left to the linter, which names it.

Constants and includes exist in the text and in the parsed module, so a file
round-trips through the pretty-printer. Before a module reaches the linter,
`expandIncludes` replaces every include with the items of its file, and
before it reaches a backend, `resolveConstants` substitutes every reference
with its value and drops the definitions. `Aihc.Lir.Inline` then splices the
inline functions. The backends and the interpreter run those two themselves
through `prepareModule`, so a caller hands them the expanded module.
`prepareModule`, and the lowering for each function it emits, also simplify
each function. A multiplication by a power of two becomes a left shift. A
pure operation, or a load, that an earlier instruction of the same block
already computed uses the earlier value. A load uses an earlier load only
when no instruction between them can write the location: a store writes its
own region, and a store without a region, a call, a fence, or an atomic
access writes all of them. A load moves to the only branch that reads its
value, when no such write is between the two places.
The native backends replace a signed 64-bit division or remainder by a
constant of 2 or more. A power of two gives a shift. Another constant gives
the high half of a multiplication. A remainder uses the quotient of an
earlier division of the same block with the same operands.
`loadModule` reads, parses, and expands a file in one step, and
`loadModuleWithIncludes` also reports the files it read, which a caller that
fingerprints its inputs needs.

```text
include "aihc_constants.lir"

const @SLOT = 8

data @info align 8 = { word @AIHC_OBJECT_ARRAY, word @AIHC_FRAME_NONE }

func @kind_of(%object: ptr) -> i64 {
entry:
  %kind = load i64 [%object + @SLOT] align 8
  %is_array = eq i64 %kind, @AIHC_OBJECT_ARRAY
  ...
}
```

A data item can also have a tag of one to seven, as in `data @value align 8 tag 1 = { ... }`.
The symbol then names the start of the item plus the tag.
Only the native ELF object writer for amd64 gets such an item now.
The linter refuses a larger tag, and the LLVM and wasm backends refuse each item with a tag.
See the pointer tags section of [native-runtime-objects.md](native-runtime-objects.md).

### Info tables

`aihc_constants.lir` defines the named field offsets for runtime info tables.
Runtime helpers read fields with direct loads. Byte fields use zero extension.
The offsets use the target word size on 32-bit and 64-bit targets.

An info table describes one kind of heap object. The header of a heap object
is the address of its info table, or a tag word in a build with enumerated
eval and apply. GC-GRIN emits one info table per object kind
as a read-only data object, so every backend receives the same layout and emits
it as bytes. No backend computes an info table of its own.

An info table is four word-wide fields followed by one `i16` field, four
byte-wide fields, and one more `i16` field. A pointer field is `ptr` and a
code field is `code`; a kind is an `i8`. Word field `k` starts at offset `k`
words. The other fields start at offset four words plus `0`, `2`, `3`, `4`,
`5`, and `6`. The table is aligned to eight bytes on every target, so bit two
of its address is zero. The table is 40 bytes on a 64-bit target and 24 bytes on
wasm32.

In a whole-program build with enumerated eval and apply, the header of a
constructor, a closure, or a thunk is a tag word and not an address. The
`backend_entry` of its table is the same word. Thus the runtime can get the
header from the table. A dispatch function and a case select their alternative
with the number in the tag word. The table of a continuation frame keeps its
code address. See the section about tag words in
[native-runtime-objects.md](native-runtime-objects.md).

A partial constructor, and a closure that takes two or more argument groups,
have one more `ptr` field, `next`, at offset four words plus `8`
(`@AIHC_INFO_NEXT_OFFSET`). No other table has this field, so read it only for
these two kinds. A unit reads `backend_entry` at `[%header + @AIHC_INFO_ENTRY_OFFSET]`.
It reads `object_kind` at `[%header + @AIHC_INFO_KIND_OFFSET]`. A field without a value is `ptr null`, `code null`,
or `0`. The fields are, in order:

| Field | Type | Meaning |
| --- | --- | --- |
| `identity` | `ptr` | The saturated constructor table of a constructor. A partial constructor names the saturated table here. A case with few constructor alternatives compares the table address in the header, which is the saturated table for every constructor a case can see. A closure or a thunk stores the `code` of its function here: the heap snapshot tool maps that address to a name. |
| `field_is_pointer` | `ptr` | A `bytes` data object with one byte per payload word: `1` for a managed pointer, `0` otherwise. Null when `field_count` is `0`. |
| `backend_entry` | `code` | The direct entry. Null when the object cannot be entered. |
| `srt` | `ptr` | The static reference table, or null. |
| `field_count` | `i16` | The number of payload words. A thunk with an owner word counts that word, which is field zero and is not a pointer. A partial constructor is the exception: every stage of one constructor shares a single table, so this field names the saturated width and the object stores what it holds in its own first payload word. The lowering rejects an object with more than 65535 payload words. The collector computes the size of a node, a closure, or a thunk from this field. An empty thunk has two words. |
| `remaining_arity` | `i8` | The number of arguments the object still requires. The lowering rejects a function with more than 255 arguments. |
| `frame_kind` | `i8` | The continuation frame kind for stack unwinding. |
| `needs_eval` | `i8` | `@AIHC_NEEDS_EVAL_FOLLOW` (`2`) for an indirection, `@AIHC_NEEDS_EVAL_ENTER` (`1`) for a thunk and a blackhole, `@AIHC_NEEDS_EVAL_OWNER` (`3`) for a thread record and a blackhole queue, and `@AIHC_NEEDS_EVAL_NONE` (`0`) for every other kind. A blackhole keeps the table of its thunk, with the tag bits in the header. The inline evaluation check reads only this field, at `[%header + @AIHC_INFO_NEEDS_EVAL_OFFSET]`, and it does not mask the header. |
| `object_kind` | `i8` | Node, closure, thunk, partial constructor, or a runtime object kind. |
| `constructor_index` | `i16` | The index of a constructor in its data declaration, from zero, and `0` for every other object that is a value. A table whose `needs_eval` is not zero has `@AIHC_INFO_NOT_VALUE_INDEX` (`65535`). Only a thunk header carries the two tag bits. With the bits, the unmasked check reads `object_kind` or a byte of this field, and each of them is not zero. Both tables of one constructor have the same index. A case with four constructor alternatives or more loads this field at `[%header + @AIHC_INFO_CONSTRUCTOR_INDEX_OFFSET]` and selects its alternative with a `switch`. A case with fewer alternatives compares the table address in the header. On a target with pointer tags, a case reads the tag, and it loads this field only for an index of six or more. The lowering rejects a data type with more than 65535 constructors, because `65535` is not the index of a constructor. |
| `next` | `ptr` | Only in the table of a partial constructor or of a closure that takes two or more argument groups. For a partial constructor, the saturated table of that constructor. For a closure, the table of the next application stage. |

An ordinary object uses the `backend_entry` signature
`(ptr, ptr, ptr, ptr, ptr, ptr, T...) -> ()`.
The first four parameters carry the thread context.
The next two parameters carry the object and its continuation.
A frame uses `(ptr, ptr, ptr, ptr, ptr, T...) -> ()`.
After the context, its entry accepts the frame and the supplied values.
A frame entry has no continuation parameter.
"Lowering from GC-GRIN" describes the context.
Each supplied value uses its Lir type.
The function loads the stored fields and tail-calls
the code of the object. A closure stage takes the values of all its
remaining argument groups. Only a closure stage with a remaining arity from
one to four has an entry, because one application supplies at most four
groups. Each enterable object gets one generated function, which calls the
code directly. Thus an entry through the info table is one indirect call, and
each kind of object has its own branch history. A thunk stub loads its
stored fields after the owner word, if the thunk has one.

A continuation can use its body as the `backend_entry` directly.
After the context, the body accepts the frame and the supplied values.
It loads the stored fields from the frame before it executes the original body.
This removes the entry stub without a second copy of the body.

This change requires one closure shape and no direct callers.
The stored and supplied types must match the original parameters.
The shape must have at least one argument group and must not exceed `grinApplyGroupLimit`.
Forward frames and externally exposed functions keep their existing entries.
A thunk can also use its body as the `backend_entry`, when the body has no direct caller and no GC reservation.
The body accepts the thunk and the continuation, and loads the free variables after the owner word.
In a build with enumerated eval and apply, a thunk with free variables has no owner word.
The body then loads the header again after the free variables, and evaluates the thunk again if another thread claimed it.
A thunk body with a reservation keeps its stub: a replay could not load the free variables again, because another capability can update the thunk in the meantime, and the collector does not scan the free variables of an evaluated thunk.
In a build with enumerated eval and apply, a thunk body with a reservation also loads its free variables.
Its replay goes to the runtime entry for thunks, which evaluates the thunk again.

The lowering puts a stub directly before its function.
If a function has more than one stub, only the first one goes there.
The amd64 and arm64 backends then leave out the jump and the alignment, and the stub runs into the function.
The symbol of the function starts no atom of its own, so a linker keeps the two together.
The other backends keep the tail call.

A body with a GC reservation replays through its frame.
The entry popped the frame, so the slow path of the reservation first moves the stack pointer back above the frame.
It passes the frame as a root, so the collector relocates the slots of the frame.
Then the body runs again from its entry and loads the relocated fields.

A frame with `AIHC_FRAME_FORWARD` has the ordinary closure object kind.
Its first field holds its parent, and its pointer bitmap describes all captured values.
Its `identity` field is null.
On a target whose frames hold an info table, its `backend_entry` field is null too.
The continuation dispatcher then passes the result registers to the parent without a call to this frame.
On a target whose frames hold a code address, the frame has code that passes all the result registers to the parent.
Both rules support abstract results without a fixed register layout.
On a target whose frames hold an info table, the dispatcher loads the `backend_entry` field of each frame that it enters, and a null entry is its only check.
A null entry on a frame of another kind stops the program.
A continuation is never an indirection, because frames live on thread stacks and only a thunk is updated.

The runtime's `AihcInfo` structure has the layout of this section on every
target: its counts and kinds are `uint8_t`. On WebAssembly `call.indirect`
checks the type of the callee, and the lowering states the signature with the
types of the supplied values at every call site, so the same enter functions
work there.

### Stack frames

The first word of a stack frame identifies the frame.
The word has one of two layouts, and `lowerFrameWord` of the target selects the layout.

- `FrameWordCode`: the word is the address of the code of the frame.
  The four bytes before the code are the signed offset of the info table from the code.
  A return loads the word and jumps to it, thus it does not read the info table.
  The `linux-amd64` and `apple-arm64` targets use this layout.
- `FrameWordInfo`: the word is the address of the info table.
  A return loads the code from the `backend_entry` field.
  The `wasm32-wasip3` target uses this layout, because WebAssembly has no data next to its code.
  The `llvm` target uses it too.
  LLVM can put data before a function.
  But LLD 21 stops with a segmentation fault when it divides a program with such data into partitions.

A pause marks each frame that it processed with one bit of the word.
With `FrameWordCode`, the code has an alignment of eight bytes and starts with a `nop`.
A return to a marked frame jumps to the instruction after the `nop`, thus a return needs no mask.
The bit is two on AMD64, where the `nop` has two bytes.
The bit is four on AArch64, where the `nop` has four bytes.
With `FrameWordInfo`, the bit is two, and a return removes it with a mask.

Each frame with `FrameWordCode` must have code, because a return does no test.
Thus a forward frame has code that passes all the argument registers to its parent.
`lowerForwardedValues` gives the types of these registers.
A value after them is in the C stack, and the code does not touch it.

A heap copy of a frame is an ordinary object, and its header is the address of the info table.
`control0#` changes the word when it copies a frame to the heap.
A resume changes the word again when it pushes the frame.

The runtime units have one text for the two layouts.
They test the constant `@AIHC_FRAME_CODE`, which the compiler sets for the target.
The C runtime gets the macro `AIHC_FRAME_CODE` for `FrameWordCode`.
C code must use `aihc_frame_info_table` to read the info table of a frame.

## Functions and blocks

```text
block ::= "cold"? label ("(" parameters ")")? ":" instruction* terminator
instruction ::= (value ("," value)* "=")? operation
```

The `cold` modifier marks a slow path that runs rarely, for example a
collection. It does not change what the block does. A call in a cold block is
a cold call, and the register allocator treats it differently (see
[Register allocation](#register-allocation)). The lowering marks the blocks
that call `aihc_heap_collect`, `aihc_stack_grow`, and the report of a failed
bounds check. An inline function spliced into a cold block is cold in all of
its blocks.

Every value is defined once. A use of a value is valid when its definition
dominates the use. A block parameter is defined at the start of the block.

The last instruction of a block is a terminator. No other instruction is a
terminator.

## Operands

An operand is a value or a literal. The type of an operand comes from the
operation. Block arguments take their types from the block parameters.

## Operations

The notation `T` is a type. `iN` is an integer type. `fN` is a float type. The
operation trap conditions are the complete list. An operation with no trap
condition never traps.

### Integer arithmetic

| Operation | Result | Semantics |
| --- | --- | --- |
| `add iN %a, %b` | `iN` | Wrapping addition. |
| `sub iN %a, %b` | `iN` | Wrapping subtraction. |
| `mul iN %a, %b` | `iN` | Wrapping multiplication. |
| `div.s iN %a, %b` | `iN` | Signed division. Rounds toward zero. Traps when `%b` is zero. Traps when the result does not fit. |
| `div.u iN %a, %b` | `iN` | Unsigned division. Traps when `%b` is zero. |
| `rem.s iN %a, %b` | `iN` | Signed remainder. The sign follows `%a`. Traps when `%b` is zero. |
| `rem.u iN %a, %b` | `iN` | Unsigned remainder. Traps when `%b` is zero. |
| `and iN %a, %b` | `iN` | Bitwise and. Also accepts `i1`. |
| `or iN %a, %b` | `iN` | Bitwise or. Also accepts `i1`. |
| `xor iN %a, %b` | `iN` | Bitwise exclusive or. Also accepts `i1`. |
| `shl iN %a, %b` | `iN` | Shift left. The count is `%b` modulo `N`. |
| `shr.s iN %a, %b` | `iN` | Arithmetic shift right. The count is `%b` modulo `N`. |
| `shr.u iN %a, %b` | `iN` | Logical shift right. The count is `%b` modulo `N`. |
| `rotl iN %a, %b` | `iN` | Rotate left. The count is `%b` modulo `N`. Also accepts `i1`. |
| `rotr iN %a, %b` | `iN` | Rotate right. The count is `%b` modulo `N`. Also accepts `i1`. |
| `clz iN %a` | `iN` | The number of leading zero bits. `N` when `%a` is zero. |
| `ctz iN %a` | `iN` | The number of trailing zero bits. `N` when `%a` is zero. |
| `popcount iN %a` | `iN` | The number of one bits. |
| `pdep iN %a, %b` | `iN` | Parallel bit deposit. The low bits of `%a` move to the set bits of the mask `%b`, in order. |
| `pext iN %a, %b` | `iN` | Parallel bit extract. The bits of `%a` at the set bits of the mask `%b` gather into the low bits, in order. |
| `mul.wide.s iN %a, %b` | `iN, iN` | Signed full multiplication. The results are the low and the high half. |
| `mul.wide.u iN %a, %b` | `iN, iN` | Unsigned full multiplication. The results are the low and the high half. |
| `quotrem.wide.u i64 %high, %low, %divisor` | `i64, i64` | Unsigned 128-bit division by a 64-bit divisor. The results are the quotient and remainder. |
| `add.carry iN %a, %b` | `iN, i1` | Wrapping addition and the unsigned carry. |
| `sub.borrow iN %a, %b` | `iN, i1` | Wrapping subtraction and the unsigned borrow. |

`quotrem.wide.u` divides `high * 2^64 + low` by `divisor`.
It accepts only `i64` operands.
It traps if the divisor is zero or the quotient does not fit in 64 bits.
The quotient overflow condition is `high >= divisor`.

Each backend uses ordinary unsigned division when the high word is zero.
AMD64 uses `divq` for the wide case.
LLVM uses one unsigned `i128` division and computes the remainder from the quotient.
ARM64 and Wasm use normalized division with two base-2^32 quotient digits.
Each digit needs at most two corrections.
This algorithm removes the previous 64-step loop.

### Comparison

| Operation | Result | Semantics |
| --- | --- | --- |
| `eq T %a, %b` | `i1` | Equal. `T` is any type, including `code`. Float comparison is IEEE 754. |
| `ne T %a, %b` | `i1` | Not equal. `T` is any type. |
| `lt.s iN %a, %b` | `i1` | Signed less than. |
| `lt.u T %a, %b` | `i1` | Unsigned less than. `T` is an integer type or `ptr`. |
| `le.s iN %a, %b` | `i1` | Signed less than or equal. |
| `le.u T %a, %b` | `i1` | Unsigned less than or equal. `T` is an integer type or `ptr`. |
| `gt.s iN %a, %b` | `i1` | Signed greater than. |
| `gt.u T %a, %b` | `i1` | Unsigned greater than. `T` is an integer type or `ptr`. |
| `ge.s iN %a, %b` | `i1` | Signed greater than or equal. |
| `ge.u T %a, %b` | `i1` | Unsigned greater than or equal. `T` is an integer type or `ptr`. |
| `flt fN %a, %b` | `i1` | Ordered less than. False when an operand is NaN. |
| `fle fN %a, %b` | `i1` | Ordered less than or equal. |
| `fgt fN %a, %b` | `i1` | Ordered greater than. |
| `fge fN %a, %b` | `i1` | Ordered greater than or equal. |

`eq` and `ne` on `fN` follow IEEE 754. NaN is not equal to any value.

### Float arithmetic

| Operation | Result | Semantics |
| --- | --- | --- |
| `fadd fN %a, %b` | `fN` | IEEE 754 addition. |
| `fsub fN %a, %b` | `fN` | IEEE 754 subtraction. |
| `fmul fN %a, %b` | `fN` | IEEE 754 multiplication. |
| `fdiv fN %a, %b` | `fN` | IEEE 754 division. Division by zero gives an infinity or NaN. |
| `fneg fN %a` | `fN` | Negation. |
| `fabs fN %a` | `fN` | Absolute value. |
| `fsqrt fN %a` | `fN` | Square root. |
| `fma fN %a, %b, %c` | `fN` | Fused multiply-add: `%a * %b + %c` with one rounding. |

### Conversion

| Operation | Result | Semantics |
| --- | --- | --- |
| `sext iN %a to iM` | `iM` | Sign extension. `M` is greater than `N`. Also accepts `i1` as `iN`. |
| `zext iN %a to iM` | `iM` | Zero extension. `M` is greater than `N`. Also accepts `i1` as `iN`. |
| `trunc iN %a to iM` | `iM` | Truncation. `M` is less than `N`. Also accepts `i1` as `iM`. |
| `itof.s iN %a to fM` | `fM` | Signed integer to float. Rounds to nearest even. |
| `itof.u iN %a to fM` | `fM` | Unsigned integer to float. Rounds to nearest even. |
| `ftoi.s fN %a to iM` | `iM` | Float to signed integer. Rounds toward zero. Traps on NaN and out of range. |
| `ftoi.u fN %a to iM` | `iM` | Float to unsigned integer. Rounds toward zero. Traps on NaN and out of range. |
| `fpext f32 %a to f64` | `f64` | Widen a float. |
| `fptrunc f64 %a to f32` | `f32` | Narrow a float. Rounds to nearest even. |
| `bitcast T %a to U` | `U` | Reinterpret the bits. `T` and `U` have the same width. One is a float type and one is an integer type. |
| `ptr.to_int %p` | `i64` | The address of a pointer. |
| `ptr.from_int %i` | `ptr` | The pointer with the given address. |

### Selection

| Operation | Result | Semantics |
| --- | --- | --- |
| `select T %c, %a, %b` | `T` | `%a` when `%c` is `1`. `%b` otherwise. `%c` is `i1`. `T` is any type. |

### Memory

```text
address ::= "[" value (("+" | "-") (integer | symbol) ("word" | "words")?)* "]"
align ::= "align" integer ("word" | "words")?
region ::= "region" ("heap" | "stack")
```

The base of an address is a `ptr` value. The offset is a constant. A term
followed by `word` or `words` counts target words instead of bytes, so
`[%header + 5 words + 3]` names the same field of an info table on a 32-bit
and on a 64-bit target. The terms accumulate, so one address may mix both
units, and `word` and `words` are the same keyword. The `ptr`, `code`, and
`word` data fields are the fields whose size follows the target word size, so
they are what a word-scaled offset walks.

A term can name a constant, such as `[%header + @AIHC_INFO_ENTRY_OFFSET]`.
The shared runtime defines info-table offsets in `aihc_constants.lir`.
Each field has one offset constant with its word and byte terms.
For example, the object kind uses `[%header + @AIHC_INFO_KIND_OFFSET]`.
Constant resolution uses the target word size to calculate each offset in bytes.

An alignment scales the same way. `align 1 word` is the alignment of a
word-sized field on every target, where a byte count either claims more than
a 32-bit target gives or less than a 64-bit target gives. An alignment is a
power of two, so a word-scaled one states a power-of-two count of words.

An alignment is a statement about the address, not a request to the machine.
The interpreter is the only consumer that enforces it: no native target
faults on an unaligned access, and WebAssembly has no alignment requirement
at all, so the wasm backend emits no alignment and an unaligned access there
is defined and merely slower. A module that overstates an alignment is
therefore wrong wherever it runs, and caught only by the interpreter.

A region names the memory an address points into. A `heap` address is a
field of a heap object: a node, a mutable variable, an array, or a byte
array. A `stack` address is a slot of a continuation frame on the stack of a
thread. A location is in one region for the whole life of the program. A
stack chunk is a heap object, but no frame slot is a field that compiled
code reads or writes as a heap object. Thus an access to one region never
aliases an access to the other region, and a backend can move a stack load
before a heap store, or a heap load before a stack store. An access without
a region may alias any access. A region is a statement, not a check: no
consumer enforces it. The region follows the alignment of a `load` or a
`store`, and the address of an atomic operation.

| Operation | Result | Semantics |
| --- | --- | --- |
| `load T address align A region?` | `T` | Read a `T` from the address. Traps when the address is not mapped. Traps when the address is not a multiple of `A`. |
| `load.invariant T address align A region?` | `T` | A `load` of a location whose contents never change while the program runs, such as a field of an info table. A backend can read the location once for all loads of the same address. The header word of a heap object is not such a location. |
| `store T %v, address align A region?` | none | Write `%v` to the address. Traps when the address is not mapped, is read-only, or is not a multiple of `A`. |
| `ptr.add %p, %i` | `ptr` | Add an `i64` to a pointer. The addition wraps at the target word size. |
| `stack.alloc N align A` | `ptr` | Reserve `N` bytes of stack memory. The contents are undefined until the function writes them. The memory lives until the function returns. Only the entry block may contain this operation. |

`A` is a power of two, in bytes or in target words. `T` is `i1` only for `load` and `store` of one byte. `T`
may be `code`. Loading a `code` value from bytes that are not the address of a
function gives a value that traps in `call.indirect`.

### Atomic memory

```text
order ::= "relaxed" | "acquire" | "release" | "acq_rel" | "seq_cst"
```

An atomic operation accesses one value at the natural alignment of its type.
It has no `align` clause. `T` is `i8`, `i16`, `i32`, `i64`, or `ptr`. The
orders have the C11 meaning. `relaxed` gives atomicity and no order. A plain
`load` or `store` names a location that no other thread can access at the
same time. Refer to the memory model section of
[multi-threaded-rts-design.md](multi-threaded-rts-design.md) for the rules
that select an operation and an order.

| Operation | Result | Semantics |
| --- | --- | --- |
| `load.atomic O T address region?` | `T` | Read a `T`. `O` is `relaxed`, `acquire`, or `seq_cst`. |
| `store.atomic O T %v, address region?` | none | Write `%v`. `O` is `relaxed`, `release`, or `seq_cst`. |
| `load.dependent T address region?` | `T` | Read a `T`. Each later load through the result occurs after this load. |
| `cas O T %expected, %new, address` | `T` | Write `%new` when the location holds `%expected`. The result is the old value. |
| `xchg O T %v, address` | `T` | Write `%v`. The result is the old value. |
| `atomic.add O T %v, address` | `T` | Add `%v` with wrapping. The result is the old value. `T` is not `ptr`. |
| `atomic.or O T %v, address` | `T` | Write the bitwise or. The result is the old value. `T` is not `ptr`. |
| `fence O` | none | Order the memory accesses before and after it. `O` is not `relaxed`. |

The read and the write of `cas`, `xchg`, `atomic.add`, and `atomic.or` are one
indivisible operation. A failed `cas` does not write. Its order then applies
to the read only, without the release part.

### Globals

| Operation | Result | Semantics |
| --- | --- | --- |
| `global.get @g` | the type of `@g` | Read the global. |
| `global.set @g, %v` | none | Write the global. |

### Calls

| Operation | Result | Semantics |
| --- | --- | --- |
| `call @f(args)` | the results of `@f` | Call a function or an extern function. |
| `call.indirect %p(args) : signature` | the results of the signature | Call the code at `%p`. `%p` is `code`. Traps when `%p` is not a function with the same signature. |

```text
signature ::= "(" (type ("," type)*)? ")" results? cc?
```

The argument types are the parameter types of the target. A call with a `c`
convention target may have at most one result.

## Terminators

```text
target ::= label ("(" (operand ("," operand)*)? ")")?
```

The arguments of a target match the parameters of the block.

| Terminator | Semantics |
| --- | --- |
| `jump target` | Continue at the target. |
| `br %c, target1, target2` | Continue at `target1` when `%c` is `1`. Otherwise continue at `target2`. `%c` is `i1`. |
| `switch iN %v { case -> target ... default -> target }` | Continue at the target of the case that equals `%v`. Without a match, continue at the default target. Without a default, trap. |
| `return operands` | Return the operands. Their types are the result types of the function. |
| `tailcall @f(args)` | Replace the current activation by a call of `@f`. The result types and the calling convention of `@f` equal those of the current function. |
| `tailcall.indirect %p(args) : signature` | The indirect form of `tailcall`. |
| `trap "message"` | Stop the program with the message. |

Switch cases are distinct literals that fit `iN`. A case may list several
literals separated by commas, for example `'K', 'k' -> kilo`. That is sugar
for one case per literal: the module holds them separately and the
pretty-printer emits one per line.

## Traps

A trap stops the program. The message of a trap is one of these strings or the
message of a `trap` terminator:

| Message | Cause |
| --- | --- |
| `integer division by zero` | `div.s`, `div.u`, `rem.s`, or `rem.u` with a zero divisor. |
| `integer overflow` | `div.s` of the minimum value by minus one. |
| `invalid float to integer conversion` | `ftoi.s` or `ftoi.u` of NaN or of an out of range value. |
| `memory access out of bounds` | A load or a store outside mapped memory. |
| `misaligned memory access` | A load or a store with an address that is not a multiple of the alignment. |
| `store to read-only data` | A store to a data object without `mut`. |
| `indirect call to a non-function` | `call.indirect` of a `code` value that is not the address of a function, for example `null`. The native backends and the LLVM backend do not check a callee that a `load.invariant code` gives. |
| `indirect call signature mismatch` | `call.indirect` of a function with a different signature. |
| `switch without a matching case` | A `switch` without a default and without a matching case. |
| `stack overflow` | The stack memory is exhausted. |

## Lint

The linter checks every rule of this document that the parser cannot check. A
module passes the linter before it reaches a backend.

A module is linted twice: as it was written, and again as the backend
receives it, after `resolveConstants` has substituted the constants and
`Aihc.Lir.Inline` has spliced the inline functions. The second pass holds
those two to the same rules as hand-written Lir. Without it nothing checks
the module a backend is handed, and a splice that dropped a value out of
scope arrives as an internal error from the backend, or as invalid output
from the tool behind it, naming neither the block nor the rule it broke.
`prepareCheckedModule` runs both; a caller that does not lint runs
`prepareModule`. A backend lints a unit it was given and lints one the
compiler lowered only under `--lint`, so the second pass costs nothing on
the modules that have no inline functions to splice. The linter reports each
error as `@symbol/block: message`. It omits the block, or the symbol and the
block, when they do not apply.

Under `--lint`, a module that the compiler lowered gets one more rule. Each
internal data object must have a name in another item of the module. Only the
module can name an internal object, so an object without a name is dead, and
the lowering must not emit it. `unreferencedDataErrors` applies this rule. A
module written by hand can contain such an object, so `lintModule` does not
apply the rule.

The test fixtures in `bin/aihc/compiler/lir/test/Test/Fixtures/lir/lint` give
the exact text of every error. Each fixture is a Lir module. Each header comment
`; error: <text>` is one expected error. The test asserts the complete list in
order.

## Interpreter

The interpreter is the reference implementation of this document. It executes a
module from a named function and reports the results or the trap. Memory is a
flat address space. Data objects, the stack, and code addresses have distinct
regions. Code addresses are not readable, and a `ptr.from_int` of a code
address is a pointer that traps on `load` and `store`. The interpreter uses a
64-bit word size. It cannot call an extern function. The interpreter runs one
thread, so an atomic operation is a plain access. It traps when the address
does not have the natural alignment of the type.

The interpreter renders results with their declared types. An `iN` result is a
signed decimal. An `i1` result is `0` or `1`. A float result uses the Haskell
`show` format. A `ptr` or a `code` result is a hexadecimal address.

The test fixtures in `bin/aihc/compiler/lir/test/Test/Fixtures/lir/eval` are
Lir modules with a function `@main` without parameters. The header comment
`; expect: <results>` gives the rendered results separated by `, `. The header
comment `; expect-trap: <message>` gives the trap message instead. Every
fixture also passes the linter and the pretty-printer round-trip.

## Lowering from GC-GRIN

`Aihc.Lir.Lower` produces one Lir module for one GC-GRIN program. Every GRIN
function becomes a Lir function with the `aihc` convention and no results.
The first three parameters are the context of the thread.
The other parameters of an exported function are the GRIN parameters in order.
A private function can take its GRIN parameters in a different order.
Then a value keeps the register that it has in the first caller of the function.
This rule also applies when a heap reservation or a safepoint gives the value a new name.
The third context parameter is the capability.
The capability points to the process-wide `AihcMachine`.
A GRIN pointer or address becomes `ptr`.
Every other GRIN value becomes `i64`.
A float uses its bit pattern, as in the native runtime ABI.

The lowering takes a `LowerTarget`: the word size, host kind, and C stack argument layout. Heap
objects have 8-byte slots on every target, so a pointer that lives in a slot
travels through `i64` on a 32-bit target and the high bytes of the slot are
zero. The word size decides the layout of the info tables, the static
reference tables, and the resume records of the scheduler. The targets are
`posixTarget64` for Linux AMD64 and LLVM, `appleArm64Target` for Apple ARM64,
and `wasip3Target` for WebAssembly. Apple ARM64 preserves the original size
of narrow C stack arguments. Narrow C register arguments retain their
extension to 32 bits.

The context of a thread is three `ptr` values:

| Parameter | Meaning |
| --- | --- |
| `%hp` | The heap pointer: the first free byte of the current space. |
| `%sp` | The stack pointer: the first free byte of the stack of the thread. |
| `%base` | The capability that runs the thread. |

The two limits are fields of the capability, as in GHC:

| Field | Meaning |
| --- | --- |
| `heap_limit` | The heap limit: the end of the space the heap pointer runs into. |
| `stack_limit` | The stack limit: the end of the stack chunk that holds the byte before `%sp`. |

A heap check and a stack check load the limit from the capability. The limit
does not stay in a register, so another thread can change it, and the next
check of the running code sees the change. The two values that each
allocation and each push change, `%hp` and `%sp`, stay in registers.

Every function that runs Haskell code takes the context first and gives it to each function it transfers control to, as it does with a
continuation. The shared helpers of the runtime units and the generated
helpers have the same prefix. Thus the context stays in registers from one
function to the next.

The capability has the fields `heap_next`, `heap_limit`, and `stack_next`.
They hold a copy of the context only where C code can read it:

- Before a C call that can allocate, collect, or read the stack pointer,
  the code stores `%hp` in `heap_next` and `%sp` in `stack_next`. After the
  call, it loads `%hp` again. Such a call is one that takes
  the capability, and a foreign call that can enter a callback. A C call
  without the capability cannot see the context, so it has no store and no
  load. A primitive that the lowering emits inline, such as an arithmetic
  operation or a comparison, touches neither the capability nor the context.
- Lir code never changes the heap limit. The runtime sets `stack_limit`
  when the stack pointer goes into another chunk: in `aihc_stack_grow`, in
  `aihc_stack_enter_chunk`, and when a thread resumes. One cold path of
  `aihc_lir_eval` grows the stack and then collects without a push into the
  new chunk. That path sets `stack_limit` back to the end of the old chunk.
- A C call from compiled code never changes the stack pointer of the
  running thread, so the code does not load `%sp` after one. A callback
  that a foreign call enters gives the stack back as it found it. The
  callback can enter another chunk, so `aihc_callback_leave` gives back the
  stack limit of the foreign call.
- The scheduler can select another thread. `aihc_lir_resume` takes the
  capability and the resumption, and it loads the context from the capability after the scheduler
  record is taken. The code before it stores the context before the C call
  that gave the resumption. The exit function takes no parameter, and the
  code that halts stores the context first.
- Where C code starts Haskell code, it loads the context from the capability:
  the `main` of the executable, the WASI P3 resumption through
  `aihc_lir_resume`, and a foreign callback. The stop frame of a callback
  stores the context before it returns.

A stack chunk has `AIHC_STACK_CHUNK_BYTES` bytes and the same alignment, so
the end of the chunk of an address is the address with the low bits set,
plus one. The stack limit is the end of the chunk of the byte before `%sp`.
The runtime keeps this rule for `stack_limit`.

The lowering keeps the control model of CPS-GRIN:

- A direct call is a `tailcall`.
- A direct expression is a sequence of instructions. The integer, float,
  address, and memory primitives become Lir operations. A primitive that needs
  the heap, the collector, the scheduler, or the host becomes a `call` of an
  extern C function.
- A case on a pointer loads the header and the `identity` field and compares
  it with the constructor tables. A case on a scalar is a `switch`.
- A heap reservation of a fixed size adds its bytes to `%hp` and branches on
  whether the result is not above the heap limit. A reservation of a dynamic
  size compares the free words with the words it wants. When they fit, the
  branch is the whole reservation, and every root and the context stay in
  their registers. When they do not, the slow block stores the live roots in
  a `stack.alloc` array, gives the machine the context, calls
  `aihc_heap_collect` with the function's static reference table, and
  reloads the relocated roots and `%hp`. The two paths meet at
  a block whose parameters carry the roots and `%hp`, so the
  code after a reservation names them the same way whichever path reached
  it.
- When the code before a reservation only reads values (constants, fields,
  WHNF tests, case tests, and cheap primitives without effects), the slow block is one `tailcall` of a shared
  helper `aihc_lir_collect_replay_<shape>`. It takes the context, the
  arguments of the function, the code of the function, the static reference
  table of the function, the words, and the info table of the replay
  closure. The helper stores the code and the arguments in the replay slots
  of the capability and calls
  `aihc_heap_collect_replay`. Then `aihc_lir_replay_entry_<shape>` loads the
  relocated arguments from the slots and enters the function again. The
  function then makes the reservation again. When the runtime suspends the
  thread, it puts the code, the table, and the arguments into a replay
  closure. The info table of the closure is `aihc_lir_replay_info_<shape>`,
  one for each shape in the unit. Only this table says which arguments are
  roots. A function with more than 128 arguments
  does not use the slots, and its slow block collects. A read from a frame that the entry popped ends the
  replay, because a collection does not relocate that frame.
- A reservation of a dynamic size compares the room below the heap limit
  in words with the size, and first tests that the heap pointer is not
  above the limit: a large allocation lowers the limit, and the stores of
  an earlier reservation can pass it.
- A store takes its object from that reservation itself: the object starts
  at `%hp`, and `%hp` advances by the words of the object. Then the store
  writes the header and the fields. Neither step touches memory other than
  the object. `GrinEnsureHeap` always reserves nursery space, even for a large batch.
- `GrinAllocate` calls `aihc_heap_allocate` for one dynamic object and returns its address.
  A nursery allocation advances `%hp` immediately. Large and pinned allocations use separate storage.
  Array initialization writes into this address without allocation or a heap pointer change.
  Initialization must finish before the next safepoint.
- GC-GRIN lint checks nursery budgets and initialization before safepoints.
  Dynamic allocations cannot supply nursery space for later stores.
  `--lint` does not select a different runtime.
- A pointer store into an existing object, through `writeArray#`,
  `writeMutVar#`, or a compare-and-swap primitive, starts with the write
  barrier. It loads the nursery base and size from the capability.
  It compares the exclusive or of the object address and aligned base against the size.
  An object outside the local nursery goes to `aihc_write_barrier` in a cold block.
  A store into a boxed array calls
  `aihc_write_barrier_at` with the element index instead, so the runtime
  can mark the card of a large array. The call allocates nothing, so it
  needs no sync of the capability.
- When such a reservation comes before the push of frames in the same
  function, it also checks the stack: the block after the heap check compares
  `%sp` plus the bytes of the frames with the stack limit. The two checks
  share the slow block. The high 15 bits of its words give the words of the
  frames. The runtime then continues the stack in the next chunk, and the
  forward frame of that chunk takes the place of the continuation argument.
  For a function that takes its own frame, the runtime copies that frame into
  the next chunk. The bit below the high 15 bits tells the runtime about this
  frame. The compiler makes no such check when that frame and the pushed
  frames have more than 200 words. The pushes after the check only add their
  bytes to `%sp`.
- A continuation frame goes on the stack of the thread. A push without such
  a check adds the
  bytes of the frame to `%sp` and branches on whether the result is not
  above the stack limit. When it is above, `aihc_stack_grow` gives the first
  frame of the next chunk and sets the stack limit to the end of that
  chunk. The push stores `%hp` in the capability first, because the runtime
  charges the new chunk to the nursery and can lower the heap limit. The
  new limit can be below `%hp`, and the next reservation then collects.
- A function that pushes frames without a heap reservation checks the stack
  chunk alone, one time for all its frames. The cold path of that check
  runs the function again, as the cold path of a reservation does. It
  collects when `%hp` is above the heap limit. A push whose frame only goes
  to an evaluation keeps its own check, because `aihc_lir_eval` and
  `aihc_lir_eval_single_entry` collect at their entry when `%hp` is above
  the heap limit.
- The slow branch of a WHNF test that pushes a frame and evaluates the value
  enters a thunk directly. When the value is a thunk with no tag bits and
  the frame and the update frame fit in the stack chunk, the branch pushes
  both frames and tail-calls the `backend_entry` of the thunk. A single-entry
  evaluation pushes no update frame. Any other value, and a push that needs
  a new chunk, goes to a shared helper `aihc_lir_force_<shape>`. It takes the
  value, the info table of the frame, and the fields of the frame. The
  helper does the two usual cases without a call of `aihc_lir_eval`. It enters
  a thunk with no tag bits as the branch does. For an evaluated thunk or an
  indirection whose field zero is a value, it pushes the frame and tail-calls
  the code of the frame with that value. In each other case, and when `%hp`
  is above the heap limit, the helper pushes the frame and tail-calls
  `aihc_lir_eval`, or `aihc_lir_eval_single_entry` for a single-entry
  evaluation. The test,
  the cold blocks that follow indirections and evaluated thunks, and the
  ready branch stay in the function.
- The `collect_replay`, `replay_entry`, and `force` helpers have one copy in
  the runtime unit for each count of pointer words from 0 to 48. The build of
  the runtime adds them to the unit of `rts.lir`: see `runtimeLirUnit`. On a
  target with 64-bit pointers, a caller gives a 64-bit integer to these
  helpers as a pointer word, so the count of the words is the full shape.
  A module has its own copy of each other shape. These are the shapes with
  more words, and on WebAssembly also the shapes with an integer. The linker
  removes the copies that a program does not use.
- `aihc_lir_eval` does the usual cases without a C stack frame. It selects
  the case with the `needs_eval` byte, which it reads through the header
  without a mask. It follows indirections and evaluated thunks. When the
  target is a value, it tail-calls the code of the continuation frame. A
  frame with an entry is in the chunk of the stack pointer, so this path does
  not compare the chunk of the frame with the stack limit. When the object
  is a thunk that no thread claimed, and the update frame fits in the chunk,
  the helper pushes the update frame and enters the thunk. Each other case
  goes to `aihc_lir_eval_slow`. A program that enumerates its thunks calls
  only `aihc_lir_eval_slow`. When `%hp` is above the heap limit, a value
  and a thunk also go there, so each path is a safepoint.
- A continue helper enters a frame: the frame becomes `%sp`. That pops the
  frame and every frame above it. When the end of the chunk of the frame
  differs from the stack limit, the frame is in a lower chunk, and a cold
  call to `aihc_stack_enter_chunk` makes that chunk young again for the
  collector and sets the stack limit.
- Compiled code returns to a continuation inline. With `FrameWordCode`, the
  return loads the first word of the frame, makes the frame `%sp`, and
  tail-calls the word with one indirect call. The code of a forward frame
  goes to the continue helper of its parent, which sets the limit of the
  entered chunk. With `FrameWordInfo`, the return loads the
  `backend_entry` of the frame. When the entry is not null, the return makes
  the frame `%sp`, and tail-calls the entry with one
  indirect call. Thus each return site has its own branch history. A frame
  with an entry is always in the chunk of the stack pointer, because a chunk
  after the first one of a stack starts with a forward frame whose parent is
  the continuation in the chunk below, and the frame that grew the stack
  took the forward frame as its parent. With `FrameWordInfo`, a forward frame goes to the continue
  helper in a cold block, which follows it and sets the limit of the entered
  chunk. The enter stub of the frame calls the code of the frame directly,
  so a return does one indirect call.
- `GrinIfWhnf` loads the header, loads the `needs_eval` byte through the header without a mask, and branches on it.
  It does no allocation or suspension.
  A zero byte sends the object to its ready branch.
  Only an object that is not a value compares the byte with `@AIHC_NEEDS_EVAL_FOLLOW`.
  An indirection in a variable is followed to its target, and the check starts again.
  A thunk with bit zero alone and a field zero that is not a thread record or a blackhole queue is evaluated.
  The check follows it to field zero in the same way.
  Other thunks take its slow branch.
  The ready branch calls the continuation function directly with its captures and result.
  The slow branch allocates a continuation frame for the same function.
  Heap reservations stay inside their branches.
- `aihc_lir_eval` creates an update frame only when it enters a thunk.
  It pushes a frame of three slots on the stack, with the resolved value and continuation as fields.
  It writes nothing into the thunk. A pause claims the thunk later.
  Info-table loads mask both header tag bits.
  The shared update continuation, `aihc_lir_cps_update`, completes the update and evaluates the result.
  The update frame has its own backend entry, `aihc_lir_cps_update_entry`, which reads the two fields of the frame.
  When the thunk is young and no pause claimed it, and the result is a value, the entry does the update and returns to the parent continuation itself.
  Every other case goes to `aihc_lir_cps_update`.
  A young thunk that no pause claimed gets the update with two stores in Lir: the result into field zero, and bit zero into the header.
  Every other thunk goes to the C function `aihc_update_blackhole`, which also wakes the waiters of its queue.
  A result that is a value goes directly to the parent continuation, and another result goes to `aihc_lir_eval`.
  Compiler modules contain no update-frame construction or synthetic update function.
- An application of an unknown function tests the kind and the remaining
  arity in the info table of the function. A closure that takes exactly the
  supplied groups is entered at the call site with one indirect call, so
  each call site has its own branch history. Any other function goes to the
  apply helper of the shape in a cold block.
- Evaluation and scheduler resumption use shared runtime functions.
  Application and continuation use shared functions for `[]`, `[ptr]`, and
  `[i64]`. The compiler emits local helpers for all other argument shapes.
  Helper names describe Lir types, rather than source types.
- The executable entry unit defines the top, final, and thread done
  continuations and the exit function. On a POSIX host it defines `main`,
  which starts the machine and returns when the exit function returns. On
  WASI P3 it exports `aihc_lir_program_start` and `aihc_lir_program_resume`
  for the C driver, which owns the IO loop: a null scheduler resumption
  means that every thread waits for IO, and the resume helper returns to the
  driver. Both functions return one when the exit function has recorded
  that the machine halted.

The lowering emits the info tables, the enter stubs, the static objects, the
static reference tables, and the address literals as data objects. Static
objects are exported and mutable. Info tables are read-only. The collector
finds static objects by address, so a Lir module needs no root section and
both collectors work with this pipeline.

### Lowering fixtures

`bin/aihc/compiler/lir/test/Test/Fixtures/lir/golden` holds the golden
fixtures of this lowering. A fixture names a GRIN program and the whole Lir
module the lowering must produce from it, so a change to the Lir a construct
compiles to shows up as a diff rather than only as a change in behaviour.
The source-to-GRIN goldens stop at GRIN and the fixtures in `asm` start at
hand-written Lir; these join the two.

```yaml
target: posix64            # optional, the default; or wasip3
check-prim-bounds: false   # optional, the default
program: |
  <GRIN>
expected: |
  <the rendered Lir module>
status: pass
reason: <what the fixture pins>
```

A fixture selects `posix64`, `apple-arm64`, `linux-amd64`, or `wasip3` as its target.
The target specifies word size, host kind, C stack argument layout, and pointer tags.
There is no accept flag. A mismatch prints the expected module and the actual
module. The `expected` block must contain the correct module.

The neighbouring `lower` directory is the wasm data-layout suite, which takes
a GRIN program all the way to wasm and asserts the shape of a global rather
than the Lir text.

## Runtime units

A runtime unit is a `.lir` file in `core-libs/aihc-rts/native`. They reach
the `aihc-rts` package through `rts.lir`, which includes them and is the one
file the `x-aihc-lir-sources` field names. Installing the package parses,
lints, and compiles that one module with the backend of the target, and its
object joins the C objects of the package in its `cbits` directory, which
every link takes object by object.
Calls between Lir and C use the `c` convention.
Calls to shared Lir helpers use the `aihc` convention.

LLVM compiles standalone Lir units and executable entry code with `-O2`.
This level does not depend on the optimization level of the program.

Runtime units take shared constants from `aihc_constants.lir` and the shared
reads of a header and an info table from `aihc_object.lir`, each with an
`include`. The constants identify object kinds, frame kinds, and scheduler
resumption kinds; the accessors are inline functions, so neither file
produces code of its own.

`x-aihc-lir-sources` names one file, `rts.lir`, which includes every other
unit. The runtime is therefore one object and a backend optimizes across the
unit boundaries. The units keep their own files, and each is still a Lir
module that parses and lints by itself.

A program links the objects of the installed package. A test harness that
needs its own runtime — an instrumented one, or one with a smaller
nursery — calls `Aihc.Testing.RuntimeArchive.buildRuntimeArchive`, which reads the
same Cabal file and builds one archive outside the store with the extra C
arguments, instead of naming the runtime sources. Moving a unit from C to
Lir then changes no test. A link places that archive after the objects that
reference it.

The units are:

- `aihc_object.lir` defines the inline functions that read a header and the
  fields of an info table: `aihc_info_table`, `aihc_info_kind`,
  `aihc_info_entry`, `aihc_follows_indirection`, and the rest. Each is
  spliced into its calls, so a unit reads as what it means and compiles to
  the loads and masks written out.

- `aihc_helpers.lir` defines `eval`, `resume`, the slot dispatchers,
  `quotrem2`, `cstring_length`, the shared update continuation
  `aihc_lir_cps_update` with its entry and its two info tables, and the
  info table of an indirection, which the C runtime also uses. It also defines `apply`
  and `continue` for `[]`, `[ptr]`, and `[i64]`. Library modules declare these functions
  as externs. Other shapes remain local, without a fixed shape limit.
  C accessors read pointer-sized info-table fields. `aihc_lir_take_resume`
  copies a scheduler record to five eight-byte slots and clears the record.
  The executable entry retains its exit helper because that helper updates
  the executable halt flag.

- `aihc_array.lir` holds the info table of a boxed array, `aihc_array_new`,
  and the bulk operations: copy, clone, shrink, and resize. The lowering
  emits the rest of the boxed-array primitives inline: the identity test is
  a pointer comparison, the length is a load, and an element access is a
  load or store. As in GHC the access is unchecked, unless the build passes
  `--check-prim-bounds`; then the lowering emits a bounds check that calls
  `aihc_array_bounds_fail` when it fails. The collector keeps `aihc_array_length` and
  `aihc_array_elements` in C, and the unit calls `aihc_array_length` for
  the object-kind check.
- `aihc_mutvar.lir` holds `aihc_mutvar_new`. A mutable reference is a boxed
  array of one element, so compiled code reads and writes it as it does an
  array element, and the compare-and-swap is a load, a select, and a store.
- `aihc_prompt_tag.lir` holds `aihc_prompt_tag_new` and its info table.
  Each tag has one header slot and no fields. The caller reserves that slot.
  The function consumes reserved heap without collection.
- `aihc_stable_name.lir` holds the stable-name table: the lookup, the
  allocation, and the layout of one entry. Two names are equal when they
  are one pointer, and the hash is the third slot of the name, so the
  lowering emits both inline. The list head and the hash counter
  are machine fields whose offsets follow the target word size, so C keeps
  `aihc_stable_names` and `aihc_stable_name_take_hash` as accessors and the
  collector still walks the list itself.
- `aihc_byte_array.lir` holds the byte arrays. The collector never traces one,
  so this unit owns the whole layout and the C runtime keeps no description of
  it. The unit holds the allocations, the bulk operations, and the atomic
  operations; the lowering emits the size, contents, and pinned reads and
  the element accesses of the index, read, and write primitives inline,
  unchecked as in GHC unless the build passes `--check-prim-bounds`, when a
  failed check calls `aihc_byte_array_bounds_fail`. Bulk moves call `aihc_memory_copy` and `aihc_memory_move`, which
  are `memcpy` and `memmove` behind a signature that states its length as
  an `i64`.
  Without `--check-prim-bounds`, `compareByteArrays#` loads the contents pointers,
  adds the offsets, and calls `aihc_memory_compare` directly.
  With that option, it calls `aihc_byte_array_compare`, which checks both ranges.
- `aihc_runtime_options.lir` holds the RTS option parser, the environment
  parser, and the program arguments. The host flattens `argv` into one buffer
  of zero-terminated strings in C, because the width of a C pointer is the
  one thing a unit does not know, and `aihc_runtime_arguments_initialize`
  removes the `+RTS` to `-RTS` options from that buffer and keeps the rest
  for `getArgs`. The entry unit of an executable with default RTS options
  calls `aihc_runtime_default_options` first, and the parser applies those
  options before the options of the buffer. The host flattens the environment the same way, and
  `aihc_runtime_environment_initialize` keeps the `AIHC_RTS_STATS` value.
  The parsed settings live in globals of the unit, and the C runtime reads
  them through `aihc_rts_heap_max_bytes`, `aihc_rts_heap_limit_enabled`,
  `aihc_rts_soft_limit_bytes`, `aihc_rts_soft_limit_set`,
  and `aihc_rts_stats_path`. No C structure describes them.

A unit reaches the C runtime only through functions, never through the fields
of a C structure, unless those fields sit one eight-byte slot apart on every
target and `aihc_runtime.c` asserts it. `AihcStableName` is the one record
with that shape today.

A unit is one file for every target, so it states no word size of its own. A
heap slot is eight bytes everywhere, so a header pointer travels through
`ptr.to_int` and `ptr.from_int` and a payload offset is a constant. A
word-shaped record uses `word` fields, which follow the target word size, and
a word-scaled address offset reads them.

## Register allocation

`Aihc.Lir.RegAlloc` assigns registers to the values of one function. It is
target-independent: a backend describes the registers it is willing to give
away and receives, for each value, either one of them or the verdict that the
value stays in a frame slot. The AArch64 and the AMD64 backends share it.

The registers come in two classes. A volatile register is clobbered by every
call and costs nothing to use. A preserved register survives a C call,
because the C callee saves it, and is clobbered by an aihc call, because an
aihc function saves nothing. So a value that lives across a C call takes a
preserved register, a value that lives across an aihc call goes to a frame
slot, and everything else takes whatever is free. No interval is ever split,
and no register is ever pre-colored. Under the C convention a preserved register
costs the function a save and a restore, so there a value takes one only once
the function touches it more often than it has exits plus the one save, with
a touch inside a loop counting for a power of ten per enclosing loop. Under
the aihc convention a preserved register is free.

A cold call does not restrict the registers of the values that live across
it. So a value keeps the register that the fast path wants, and the cold
block saves the value around the call. The allocation gives each cold call a
list of saves: the register of each value that is live after the call and
that the call clobbers, and the place that keeps the value during the call.
The live-out sets give this list exactly, so a value that is dead at the call
costs no save. The backend saves the values before the argument moves and
restores them after it moves the results. A backend that stores and loads
two registers with one instruction keeps the values in one area of the frame,
in pairs, and only the odd value out goes to a register. Another backend
keeps each value in a preserved register when the call is a C call, nothing
holds the register at the call, and the register costs nothing more. Else,
the value goes to the frame. A save and a restore cost code, so a hint gives
a volatile register to a value that lives across a cold call only when the
hint spares enough moves: the convention sites and the partners that name
the register must be at least one and a half times the instructions that
the saves cost. A save and a restore cost two moves, or one instruction when
the backend pairs them. A value that lives across a cold call and takes no
hint prefers a preserved register, because then it needs no save. When no
preserved register is free, the value needs a save in each register, so it
takes its hint after all.

A hint is a register the scan tries first. Parameters, call arguments, call
results, and returned values are hinted with the register the convention
puts them in. The two conventions can pass arguments in different
registers, so an argument takes its hint from the convention of its callee,
and a parameter from the convention of its function. The argument of a jump and the block parameter it reaches are
partners: each prefers the register the other already has, and failing that
the register the other was hinted with. The result and the operand of a
`ptr.to_int` or a `ptr.from_int` are partners too, because the conversion
does not change the bits. Last, a result prefers the register
of an operand of its own instruction, which is free exactly when the operand
dies there; on a two-operand machine that is the difference between one
instruction and two. A hint that is not free at the time is dropped, so
hints cost nothing in correctness and buy most of the moves that a
convention would otherwise need. The value an instruction consumes may hand
its register to the value the instruction defines, which every instruction
a backend selects has to tolerate: it reads every operand before it writes a
result, or computes in a scratch register first.

The allocator numbers the blocks in the order the function states them,
computes live-in and live-out sets, and gives each value one interval from the
lowest to the highest position at which it is live. The interval has no holes
and the allocator never splits one, so a value that dies and revives inside
its span keeps its register throughout. That costs registers on a wide
function and buys independence from the block order: the result is correct
whatever order the blocks arrive in and whatever the loops look like. The scan
takes the parameters first, in their order, and then walks the other
intervals in order of their start. Thus a parameter that must move to a
preserved register cannot take the register that an earlier parameter
arrives in. The scan hands out the first free
acceptable register, hints first and then the pool in preference order, and
when nothing is free sends the acceptable interval that reaches furthest to
a frame slot.

## Backends

Every backend lints the module first. No backend checks the alignment of a memory access, a store to read-only
data, or the signature of an indirect call. A misaligned access gives the result of the hardware, and a store to
read-only data is a memory fault. Every backend checks an indirect call of
`null`, with one exception. The native backends and the LLVM backend do not
check a callee that a `load.invariant code` gives. That load reads the entry of
an info table, and code enters only an object with an entry. A `null` callee is
then a memory fault.

The fixtures in `bin/aihc/compiler/lir/test/Test/Fixtures/lir/asm` are Lir
modules with one companion file per native backend holding the assembly that
backend produces. They are small and aimed at the register allocator, so a
change of allocation or of instruction selection reads as a diff of real code
rather than as a change of some object bytes. Run the suite with
`AIHC_ACCEPT_ASM=1` to rewrite the companion files.

The AMD64 and AArch64 backends compute the address of a `stack.alloc` in each block that reads it.
A block computes the address before its first read, and computes it again after each call.
Thus the address needs no register on other paths and no slot across a call.

An enter stub only loads stored values and jumps to its target.
The AMD64 and AArch64 backends do not use the allocator for a stub when all its values fit in registers.
They put the loads and the moves of the supplied values in one group.
An entry of the group comes after all other entries that read its destination.
Thus each value goes directly into its argument register, and a load can write the register of its own base.
A cycle first copies one register to a scratch register.

### AArch64

`Aihc.Arm64.Lir` assembles the module with the direct Mach-O writer:

- The allocator hands out `x0` to `x13` as volatile registers and `x19` to
  `x28` as preserved ones; `x14` to `x17` are the scratch registers of
  instruction selection. A value the allocator spills lives in an 8-byte
  frame slot. Instruction selection reads a register operand in place, loads
  a slot or a literal into a scratch register, folds a small literal into
  the immediate of `add`, `sub`, and `cmp`, and writes the result straight
  into its home. A comparison that only the branch of its block reads is not
  materialized: the block compares and branches on the flags, or on the
  register itself against zero.
  A single-use bit mask followed by an equality test against zero uses
  `tbz` or `tbnz`. The object writer starts with an inverse bit test and an
  unconditional branch. It removes the second instruction when the exact
  displacement fits the signed 14-bit word range. Each expansion keeps
  the long branch, so this process stops without a function-size limit.
- The arguments of a call, the values of a return, and the arguments of a
  jump are one parallel move each: every source is read before the
  destination it lives in is written, a cycle is broken through a scratch
  register, and a value that is already where the convention wants it costs
  nothing.
- The `aihc` convention passes 24 arguments in registers: the first five in
  `x19` to `x23`, the next eight in `x0` to `x7`, the next six in `x8` to
  `x13`, and the next five in `x24` to `x28`. The rest go in a 16-byte
  aligned block on the stack. The first five arguments of a lowered
  function are the context and its first GRIN argument, and a C call
  preserves their registers, so they stay in place across a C call. The callee pops the
  stack block. Results come back in `x0` to `x7`. An aihc function preserves no
  register, so one that calls nothing and spills nothing has no frame: it
  leaves the stack pointer where it found it. A function with a frame saves
  the frame pointer pair and keeps its slots below it. An aihc function
  that spills nothing has no frame for its full body. Each block that makes
  a call has its own frame: one `stp` at the start of the block saves the
  frame pointer pair and reserves the stack allocations above it, and one
  `ldp` before the terminator removes them. Thus, the path that does not
  call, which is usually the hot path, has no frame setup. The block frame
  does not change `x29`, which still points to a valid frame record. An
  instruction that uses a stack allocation must be in a block that calls,
  and a terminator must not use one. Otherwise, the function keeps a frame
  for its full body. The backend does not set a stack allocation to zero.
  A tail call writes
  its outgoing block in place of the incoming one when it is no larger,
  moves the stack pointer down to make room when it is larger and there is
  no frame, and otherwise builds the block below the frame and copies it up
  once the frame is gone. The stack does not grow.
- The `c` convention is the procedure call standard with one result. The
  first eight integer arguments and the first eight float arguments go in
  registers. The two classes have
  separate registers and separate counters, so a parameter takes the register
  at its position within its own class rather than among all of them. The
  other arguments go on the stack at their natural size and alignment. A float
  moves through a scratch register at the boundary, which leaves the argument
  register of the same number free for an integer of its own. A C function
  saves the preserved registers it uses, and all of them when it calls an
  aihc function, since that call clobbers them.
- The offset before the code of a frame is a pair of Mach-O relocations,
  `ARM64_RELOC_SUBTRACTOR` and `ARM64_RELOC_UNSIGNED`. The word has its own
  symbol, so the linker cannot move it away from the code.
- A narrow integer is canonical: an `iN` value is zero-extended to 64 bits.
  Signed operations sign-extend the operands first.
- A 32-bit or 64-bit rotate uses `ror`. A left rotate uses the opposite count.
  A single-use constant rotate can become an operand of `and`, `orr`, or `eor`.
  The selector combines these operations before register allocation.
- A single-use constant left shift that an `i64` addition or a `ptr.add`
  reads is the shifted register operand of `add`. A single-use `ptr.add` of
  a register index that a load reads is the register offset of the load. The
  index has no shift, or a shift by the logarithm of the access size.
- The carry of `add.carry` or the borrow of `sub.borrow`, at 64 bits, stays
  in the flags when only one `i64` addition reads it, through a `zext`. The
  addition moves to the position after the operation, and it is `cinc`.
- `clz` and `ctz` are `clz` and `rbit` followed by `clz`. AArch64 has no
  population count of a general register, so `popcount` goes through the
  vector unit with `cnt` and `addv`, which the base architecture requires.
- `pdep` and `pext` are loops over the set bits of the mask, since the base
  architecture has no scalar bit deposit or extract. A deposit walks the
  mask from its lowest set bit; an extract walks it from its highest set
  bit, which `clz` finds.
- `fma` is `fmadd`.
- The atomic operations use the LSE instructions of ARMv8.1, which every
  Apple ARM64 processor has. `cas`, `xchg`, `atomic.add`, and `atomic.or`
  are `cas`, `swp`, `ldadd`, and `ldset`. The order selects the `a` and `l`
  forms. An acquire or a sequentially consistent load is `ldar`, and a
  release or a sequentially consistent store is `stlr`. A relaxed access and
  `load.dependent` are plain loads and stores. The address dependency of a
  plain load gives the order of `load.dependent`. An acquire `fence` is
  `dmb ishld`, and the other fences are `dmb ish`.
- A trap writes its message and a newline to the standard error stream and
  exits with status one.

### AMD64

`Aihc.Amd64.Lir` assembles the module with the direct ELF writer. It has the
design of the AArch64 backend:

- The allocator hands out `rax`, `rcx`, `rdx`, `rsi`, `rdi`, `r8`, and `r9`
  as volatile registers and `rbx` and `r12` to `r15` as preserved ones;
  `r10` and `r11` are the scratch registers of instruction selection. A
  function that divides or multiplies wide keeps `rax` and `rdx` for
  `rdx:rax` as well, and a function that shifts by a variable count keeps
  `rcx` for `cl`; every other function hands those to the allocator too. A
  two-operand instruction computes in place when its result already sits in
  the register of its left operand, which the allocator arranges when the
  operand dies there, and an addition of an immediate into another register
  is one `lea`.
- The `aihc` convention passes the first eleven arguments in `rbx`, `r12`,
  `r13`, `r14`, `r15`, `rdi`, `rsi`, `rdx`, `rcx`, `r8`, and `r9` and the
  rest in a 16-byte aligned block above the return address. The first five
  arguments of a lowered function are the context and its first GRIN
  argument, and a C call preserves their registers, so they stay in place
  across a C call. A
  tail call with a stack block uses `rax` after the argument moves, so `rax`
  carries no argument. The callee pops the block with `ret imm16`. Results
  come back in `rax`, `rdx`, `rcx`, `rsi`, `rdi`, `r8`, `r9`, and `r10`. An
  aihc function that calls nothing and spills nothing has no frame: the
  stack pointer stays on the return address. An aihc function that spills
  nothing has a frame only in the blocks that make a call, as on AArch64.
  The return address is already on the stack, so that frame is one `sub`
  and one `add` of the stack pointer. It holds the stack allocations and
  aligns the stack for the call.
  A tail call writes its
  outgoing block in place above the frame and moves the return address up
  when the block is no larger than the incoming one, moves the return
  address down to make room when it is larger and there is no frame, and
  otherwise builds the return address and the block below the frame and
  copies them up once the frame is gone.
- The `c` convention is the System V convention with one result. The first
  six integer arguments and the first eight float arguments go in registers,
  with a separate counter for each class. The other arguments go on the stack
  in argument order, and each one takes eight bytes. A C tail call writes its
  stack arguments in place of the stack arguments of the caller when they
  fit. Otherwise, the function calls and returns. A float travels as its bit
  pattern and moves through an `xmm` register at the boundary. A C function saves the preserved
  registers it uses, and all of them when it calls an aihc function.
- The offset before the code of a frame is the displacement of a `lea`
  instruction that ends at the code. The linker thus applies an ordinary
  relocation, and a disassembler can read the bytes.
- Each AMD64 load has acquire order, and each plain store has release
  order. Thus every atomic load, `load.dependent`, and a relaxed or release
  store is a plain `mov`. A sequentially consistent store and `xchg` are
  `xchg`, `atomic.add` is `lock xadd`, and `cas` is `lock cmpxchg`. AMD64 has
  no or that gives the old value, so `atomic.or` is a loop of `lock cmpxchg`.
  A function with `cas` or `atomic.or` keeps `rax` and `rdx` from the
  allocator, as a division does. A sequentially consistent `fence` is
  `mfence`. The other fences need no instruction.
- Rotates use `rol` or `ror`, with an immediate count or `cl`.
  A constant 32-bit or 64-bit rotate uses `rorx` when the source and destination registers differ.
  This instruction avoids a copy and preserves the flags.
- `clz`, `ctz`, and `popcount` are `lzcnt`, `tzcnt`, and `popcnt`, and
  `pdep` and `pext` are the BMI2 instructions of the same name.
- `fma` is `vfmadd213sd` or `vfmadd213ss`.
- The `linux-amd64` target needs a processor with POPCNT, LZCNT, BMI1, BMI2, and FMA3.
  The `linux-amd64-portable` target uses the same backend and only the x86-64 baseline with SSE2.
  The type `Aihc.Native.Amd64Level` selects the instructions.
  The registers, the calling conventions, and the frames are the same.
- In portable code, `clz` is `bsr`, `ctz` is `bsf`, `mul.wide.u` is `mul`, and a rotate is always `rol` or `ror`.
  `Aihc.Amd64.Portable` replaces the other operations before register allocation.
  `popcount` becomes arithmetic.
  `pdep` and `pext` become calls to `aihc_bit_deposit` and `aihc_bit_extract` of the runtime.
  `fma` becomes a call to `fma` or `fmaf` of libm.
- A trap writes its message and a newline to the standard error stream and
  exits with status one.

### LLVM

`Aihc.Llvm.Lir` renders textual LLVM IR that Clang compiles for the host:

- The `aihc` convention is `tailcc`, and a `tailcall` is a `musttail` call
  followed by `ret`, so LLVM verifies that the stack does not grow.
- A `call` to an `aihc` function that can pass stack arguments goes through
  a `noinline` shim. Such a call has more than six integer or more than eight
  float arguments. The shim makes the call and returns immediately. A
  `tailcc` callee removes its stack arguments. At `-O0`, LLVM for AArch64 can
  put a spill reload before the caller moves the stack pointer back, and the
  reload then reads the wrong slot (issue #2254). The shim has no reload
  after its call.
- Block parameters are `phi` instructions. Every edge with arguments goes
  through its own block, so a target reached twice from one predecessor has
  one `phi` entry per edge.
- The operations that trap check their operands and branch to a block that
  writes the message to the standard error stream and exits with status
  one.
- `pdep` and `pext` call internal functions of the module that loop over
  the set bits of the mask, since LLVM has no portable intrinsic for them.
- `fma` is the `llvm.fma` intrinsic.
- The atomic operations are `load atomic`, `store atomic`, `cmpxchg`,
  `atomicrmw`, and `fence`. A relaxed order is `monotonic`. LLVM gives no
  order for an address dependency, so `load.dependent` is an acquire load.
- An access with a region carries type-based alias metadata. The `heap`
  and `stack` regions are two scalar types under one root, so LLVM treats
  a load from one region as no alias of a store to the other. An access
  without a region may alias both. The root is not the root Clang gives C
  code, so a C access may alias either region.

### WebAssembly

`Aihc.Wasm.Lir` renders WebAssembly in the assembly syntax of LLVM MC, which
Clang assembles:

- Every value is a local. The narrow integer types, `ptr`, and `code` are
  `i32`; `i64`, `f32`, and `f64` are themselves. A `code` value is an index
  into the function table.
- `pdep` and `pext` call helper functions that the backend adds to the
  module, as Lir loops over the set bits of the mask, since WebAssembly has
  no bit deposit or extract.
- `fma` calls `fma` or `fmaf` of the C library, since WebAssembly has no
  fused multiply-add.
- A function with a reducible control-flow graph becomes nested `block`,
  `loop`, and `if` constructs that follow its dominator tree, as in "Beyond
  Relooper" (Ramsey, ICFP 2022). A loop header is in a `loop`. A merge node
  follows a `block` in the code of its immediate dominator. Every other
  block goes at the place of its one forward edge. A jump assigns the
  parameters of the target and then continues at the target or branches
  to the construct that ends at it.
- An irreducible function is one loop with one nested block per Lir block
  and a `br_table` on the current block index.
- Both conventions are the WebAssembly convention. A `tailcall` is
  `return_call`, and `call.indirect` states the signature.
- `stack.alloc` reserves memory on the shadow stack below `__stack_pointer`.
  When possible, only the blocks that use the memory make a frame. The other
  paths do not touch `__stack_pointer`. This is possible when each block
  that makes a call uses the memory, or when no block reads a byte of the
  memory that it did not write before. Otherwise one frame lasts for the
  whole function.
- The full 64-bit multiplications are Lir helper functions that the backend
  adds to the module.
- A module without shared memory runs one thread, so each atomic operation
  is a plain load and store, and a `fence` is no instruction.
- A trap calls `aihc_lir_trap` with the message and its length and then
  executes `unreachable`. The WASI P3 host has no synchronous error stream,
  so its `aihc_lir_trap` drops the message and traps.

## Binary format

The binary format is not specified yet. It will use deterministic CBOR with a
symbol table and dense value indices.

## Example

```text
func @sum(%xs: ptr) -> i64 {
entry:
  jump loop(%xs, 0)

loop(%p: ptr, %acc: i64):
  %tag = load i8 [%p] align 1
  switch i8 %tag {
    0 -> done(%acc)
    1 -> cons(%p, %acc)
  }

cons(%cell: ptr, %sum: i64):
  %x = load i64 [%cell + 8] align 8
  %next = load ptr [%cell + 16] align 8
  %sum2 = add i64 %sum, %x
  jump loop(%next, %sum2)

done(%result: i64):
  return %result
}
```
