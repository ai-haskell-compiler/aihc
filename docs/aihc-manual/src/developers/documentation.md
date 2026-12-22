# Documentation comments design

This page gives the design of the storage of Haddock documentation comments in AIHC.
The compiler collects the comments of each module and stores them in a table.
The repl command `:doc` and the Template Haskell function `getDoc` read the table.
The `doctest` command is a plan.

## Goals

Three consumers need the documentation comments of a module:

| Consumer | What it reads | Key |
| --- | --- | --- |
| `:doc` in the repl | The comment of a name in scope. The name is frequently from a different package. | A name |
| `getDoc` in Template Haskell | The comment at a `DocLoc` value: a module, a declaration, an argument of a declaration, or an instance. | A name, a name with an argument position, or an instance head |
| `doctest` | The text and the location of each comment of a local package. | None |

No consumer reads the documentation from a node of the syntax tree.
Two consumers use a name as the key, and the name can be from a package in the store.
Thus the stored form is a table with a name as the key, and each module has one table.

## Alternatives

The parser removes comments from the syntax tree.
There were three methods to connect a comment to its declaration.

| Topic | Attach by source span | Doc strings in the syntax tree | Wrapper node |
| --- | --- | --- | --- |
| Change of `aihc-parser` | None | New syntax nodes and a new major release | One new node type for each documented syntax class |
| Effect on `aihc-resolve`, `aihc-tc`, and the FC modules | None | Each component must handle the new nodes | Each component must remove the wrapper |
| Accuracy | The layout rule for `-- ^` is an emulation | Exact | Exact |
| Comment in a position that Haddock does not permit | The comment stays without an owner | The grammar must accept or reject it | The grammar must accept or reject it |
| Section headings and named chunks | They are in the comment list | They are not part of a node, so a separate list is necessary | A separate list is necessary |
| Cost for a module without documentation comments | One text search | Each parse pays the cost | Each parse pays the cost |

AIHC attaches comments by source span.
GHC uses the same method.
Since GHC 9.0, the grammar of GHC has no documentation comments.
The lexer of GHC collects them, and a later pass attaches them by source location.
GHC then writes a table with a name as the key into the interface file.

`aihc-haddock` used this method before the compiler did.
The compiler and `aihc-haddock` now share the code that collects the comments.

## Pipeline

```text
text after CPP ──► lexer ──► documentation comments ─┐
       │                                             ├─► documentation table ──► docs.cbor
       └────────► parser ──► syntax tree ────────────┘
```

The library `aihc:doc` has the two steps of this pipeline.
It depends only on `aihc-parser`.

### Collection

`Aihc.Doc.Comment.collectDocComments` lexes the text of a module and gives its documentation comments in source order.
Each comment has these fields:

- Its kind: `-- |`, `-- ^`, a named chunk `-- $name`, or a section heading `-- *`.
- Its text without the comment syntax and without the marker.
- Its source span.
- The span of the code token before it and the span of the code token after it.

The lexer must read the same text as the parser.
For a module that uses CPP, this is the text after CPP.
If the two texts were different, the spans of the comments and the spans of the tree would not agree.

The compiler uses `declarationDocComments`, which lexes only a part of the text.
It does not lex a top-level declaration that has no `-- |` marker and no `-- ^` marker.
It also does not lex the text between two such declarations if that text has no marker.
The positions of the declarations come from the syntax tree.
The result has all comments that can document a declaration, but it does not have all headings and all named chunks.
Thus `aihc-haddock` uses `collectDocComments`.

### Attachment

`Aihc.Doc.Table.moduleDocs` walks the syntax tree and claims each comment by position:

- A `-- |` comment documents the node that starts at the code token after the comment.
- A `-- ^` comment documents the innermost node that contains the code token before the comment.

A parent claims a `-- |` comment before its children.
A parent claims a `-- ^` comment after its children.
A claim removes the comment, so each comment has only one owner.

GHC lets a documentation comment take part in layout.
A `-- ^` comment at the indentation of a block, or to the left of it, closes that block.
The walk emulates this rule with a column check.
Thus a `-- ^` comment in column one after a class body documents the class and not its last method.

A constructor, its arguments, and its fields are not layout items.
For these nodes, the column check uses the column of the data declaration.
GHC ignores a `-- ^` comment after the closing brace of a record constructor, and the walk does the same.

A signature and a binding of the same name can each have a comment.
The name gets the two texts with an empty line between them.

A declaration that a Template Haskell splice makes has no source span.
Thus it gets no comment from the source file.
A splice gives documentation to such a declaration with `putDoc`.

## Documentation table

`Aihc.Doc.Table.ModuleDocs` is the table of one module.
A text in the table is the raw text of the comment, not parsed Haddock markup.
Each consumer does its own work on the text.

| Field | Key | Content |
| --- | --- | --- |
| `moduleDocsHeader` | None | The comment before the module header. |
| `moduleDocsDecls` | A namespace and the name of a declaration | The comment of the declaration. |
| `moduleDocsArgs` | A namespace, a name, and an argument position | The comment of one argument of a signature or of a constructor. The first argument has the position 0. |
| `moduleDocsInstances` | The key of an instance head | The comment of the instance. |

The namespace is the term namespace or the type namespace.
A data constructor, a record field, a class method, and a pattern synonym are terms.
A class and a type family are types.

The table does not need name resolution.
A top-level declaration of a module `M` of a package `P` has the global name of `P`, `M`, its namespace, and its text.
Thus the module of a table and the key of an entry together are a global name.

An instance has no name.
`instanceHeadKey` makes a text key from the head of an instance.
Two heads have the same key if they are the same when you ignore these items:

- The qualifier of each name.
- The name of each type variable.
- Brackets, kind annotations, the context, and the `forall`.

Thus the head from a source file and the head from a Template Haskell `Type` value give the same key.

## Documentation artifact

The resolve task of a unit writes the table of each module of the unit to the file `docs.cbor`.
The file is in the artifact directory of the module, with `resolve.cbor` and `type.cbor`.
`Aihc.Cli.DocArtifact` encodes and decodes the file.

The resolve task has the syntax tree after the splices of the module ran.
The task calls `sourceModuleDocs` to get the table from this tree and the text of the module.
The source record of a module does not keep the comments, because the comments of all the modules of a large package use much memory.

A package in the store keeps the `docs.cbor` file of each of its modules.
Thus `:doc` and `getDoc` can read the documentation of a dependency without its source files.

### Stamps

The digest of the source file is an input of the resolve stamp of a unit.
Thus a change of a comment runs the resolve task of the unit again, and the task writes the table again.
The `docs.cbor` files of a unit are in the file list of its resolve stamp.
A unit with a missing or changed `docs.cbor` file does not reuse its resolve artifacts.

The scope digest and the type digest of a module do not include its documentation.
Thus a change of only a comment does not compile the modules that import the module again.

A unit with a splice is different, because the splice can call `getDoc`.
Such a unit has one stamp input for the `docs.cbor` file of each module that it imports.
The resolve stamp and the type stamp of the unit both have these inputs.
A change of a comment in an imported module thus runs the splices of the unit again.

## Consumers

### The `:doc` command

`Aihc.Cli.Repl.showDocumentation` does the command `:doc NAME`:

1. It writes a module that has only the imports of the session and the imports of the earlier inputs.
2. `sessionScope` parses that module and makes its scope. It does not compile the module.
3. The command finds the name in the term namespace and in the type namespace. Each result is a global name.
4. For each global name, `sessionModuleDocs` reads the `docs.cbor` file of its module, and the command shows the comment of the name.

The command shows the raw text of the comment.
A name that an input of the session defines works in the same way, because each input is a module of the session package.

### The `getDoc` function

A splice sends a `GetDoc` request with a `DocLoc` value to the compiler.
The compiler looks in this order:

1. The documentation that a splice of the same module added with `putDoc`.
2. The documentation that a splice of a different module of the package added with `putDoc`.
3. The documentation table of the module of the location.

| Location | Table that the compiler reads |
| --- | --- |
| `ModuleDoc` | The table of the module of the splice. |
| `DeclDoc name` | The table of the module of the name. |
| `ArgDoc name position` | The table of the module of the name. |
| `InstDoc type` | The tables of the module of the splice and of the module of each global name in the type. |

The field `spliceRequestDocs` of a splice request gives the table of a module.
The `docs.cbor` file of the module of the splice is not complete when the splice runs.
For this module, the compiler makes the table from the syntax tree before the splices.

### The `doctest` command

This command is a plan.
The command will read the comments of the source files of a local package with `collectDocComments`.
It does not need the attachment or the `docs.cbor` files.
It will find the `>>>` examples in each comment, evaluate them in a repl session, and report a failure at the span of the comment.

## Limits

- The column check for `-- ^` is an emulation of the layout rule of GHC. It can disagree with GHC in unusual layouts. The comparison tests of `aihc-haddock` find such differences.
- A comment before a method in an instance body has no owner. Haddock also does not show it.
- `getDoc` with `InstDoc` does not find an orphan instance in a module that is not the module of the splice.
- A unit with a splice has stamp inputs only for the modules that it imports directly. If a splice reads the documentation of a name that the unit gets through a re-export, a change of that comment does not run the splice again.
- `:doc` does not show the documentation of a module, of an argument, or of an instance.
- `aihc-haddock` has its own walk of the syntax tree in `Aihc.Haddock.Build`, because it makes a larger model. It shares only the collection and the claim functions with the compiler.
