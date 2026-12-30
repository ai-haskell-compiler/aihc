# Optimization remarks design

This page gives the design of optimization remarks in AIHC.
An optimization remark is a structured record of one decision of an optimization pass.
It tells you which transformation a pass applied, which transformation it did not apply, and the reason.

Stage 1 of the [stages](#stages) is in the compiler.
The inliner makes remarks, `aihc build --remarks` writes them, and `aihc-dev remarks` reads them.
The other stages are a plan.

## How to get the remarks of a program

Build the program with an optimization level and the option `--remarks`:

```bash
aihc build demo/Main.hs -O2 --remarks
```

The passes of this build make the remarks.
Thus, the remarks are the decisions of the build that made the executable.
The build writes them to `remarks.jsonl` files in the build root, which is `.aihc-target`.

Then, read the remarks with `aihc-dev remarks`:

```bash
aihc-dev remarks --module Main --summary
```

Add filter options to ask a question:

```bash
aihc-dev remarks --subject Main:main --status missed
```

```bash
aihc-dev remarks --target Main:step
```

For this function, the last command prints one line:

```haskell
step :: P -> Int -> P
step (P a b) x = if even x then P (a + x) b else P a (b + x)
```

```text
exe:Main:main$float$19: pass 19, inline grow [1]: applied exe:Main:step: inlined (charge exempt, growth 7)
```

These rules apply:

- The level of the remarks is the level of the build. The default level of `aihc build` is 0. At level 0, no pass runs, and the build makes no remarks.
- At level 1, each module of the program gets a file. Each remark is a decision about that module.
- At level 2 and at level `s`, the passes run on the merged program. One file has the remarks of each value that the program reaches, also the values of the dependencies. Use `--package` or `--module` to select your values.
- The package of a main module has the name `exe` in a remark, such as `exe:Main:main`.
- `aihc test` and `aihc install` have the same option. `aihc install` writes the files in the store entry of the package.
- A build without `--remarks` removes the remark file of each unit that it compiles. Thus, a remark file is always from the last build of its unit.

`aihc-dev` is an executable of the AIHC repository.
If you do not have it, build it from the root of the repository:

```bash
aihc build bin/aihc --executable aihc-dev -O1 -o .aihc-target/bin
```

You can also read a `remarks.jsonl` file with `grep` or `jq`, because each line is complete.

The inliner can copy a small value into each caller and then remove the value.
Such a value is not a subject.
Use `--target` to find the sites that got its copy, and examine the callers.

## Goals

A developer frequently asks these questions about a slow program:

- Why did the inliner not copy this function at this call?
- Why did the compiler not specialise this function for this dictionary?
- Why does this function take a boxed argument?
- Why did this rewrite rule not fire?

At this time, the answer needs a dump of each pass and a comparison by eye.
A remark gives the answer directly.

The primary reader of a remark is an AI agent that does optimization work on the compiler.
Thus, the design has these rules:

- Each remark is one independent record, so a text search finds it.
- Each reason is a stable code, not a sentence, so a tool can filter and count the reasons.
- Each remark has the numbers that made the decision, such as a growth and its limit.
- A query command gives a small answer to a small question, so the agent does not read a full file.

The remarks are for compiler developers.
`aihc build` writes them, because only the real build knows its level, its flags, and its dependencies.
A different command would build the program again, and its options could be different from those of the real build.
`aihc-dev remarks` only reads the files.

LLVM has the same feature.
Its passes write `Passed`, `Missed`, and `Analysis` remarks to a YAML file.
AIHC uses the same three types of remark.
AIHC does not use the LLVM file format, because the LLVM tools need a source line for each remark.
System FC has no source lines.

## Current state

The System FC passes are pure functions.
`runPass` in `Aihc.Fc.Pass` gives the new program and a `PassReport`.
A `PassReport` has the program size before and after the pass, and a text with counts.
The option `--verbose` prints one line for each report.

The decision functions give a `Maybe` or a `Bool`.
Thus, the reason for a negative decision is lost where the function gives `Nothing`.
Examples are `decideSite` in `Aihc.Fc.Simplify.Site`, `splitFunction` in `Aihc.Fc.WorkerWrapper`, and `specialiseLoop` in `Aihc.Fc.CallPattern`.

## The remark record

The module `Aihc.Fc.Remark` declares the remark type.
A remark has these fields:

| Field | Content |
| --- | --- |
| `unit` | The module that the pass ran on, or `program` for a whole program. |
| `pass` | The name of the pass, as `passName` gives it. An example is `inline grow [1]`. |
| `phase` | The phase of the pass, if the pass has a phase. |
| `step` | The position of the pass in the pass plan. The first pass has the number 0. |
| `status` | `applied`, `missed`, or `analysis`. |
| `subject` | The top-level value that contains the site. |
| `target` | The item that the decision is about. Examples are a callee, a parameter, and a rewrite rule. |
| `reason` | The reason code. Each pass has its own set of codes. |
| `detail` | The values that made the decision. The reason code selects the keys. |
| `count` | The number of sites that have this remark. |

An `applied` remark records a transformation that the pass did.
A `missed` remark records a transformation that the pass considered and did not do.
An `analysis` remark records a fact that an analysis found, such as the demand on a parameter.

In the compiler, the reason is a constructor of a sum type, and each pass has one such type.
The constructor fields are the values of `detail`.
The pass does not make text.
Only the functions `reasonCode` and `reasonDetail` change a reason into its code and its values.

A later stage adds the key `local` for the local function that contains the site.

### Names

A subject and a target are fully qualified names: the package, the module, and the name.
This is the format that the ticky reports use, such as `text:Data.Text:append`.

A pass can make a new top-level value from a source value.
Examples are a worker (`$w`) and a specialised copy (`$s`).
In stage 2, a remark on such a value gets the key `parent` with the name of the source value.
Then, a filter on a source function also finds the remarks on its workers and its copies.

### Locations

A remark has no source line in the first stages.
The subject name and the target name identify the site.
If the subject has more than one site with the same target and the same reason, the sites share one remark, and `count` gives their number.

A later stage puts the source span of the declaration on each top-level value.
Then, a remark also gives the file and the line of its subject.
An expression does not get a source span.
A span on each expression uses memory, and each rewrite must then keep it correct.

## Collection

`PassEnv` has the switch `envRemarks`.
`PassReport` has the list `reportRemarks` and the phase of the pass.

The switch is off in a build without `--remarks`.
With the switch off, a pass builds no remark.
The remarks never change a decision of a pass.
Thus, the program that the compiler makes is the same with and without remarks.

`--remarks` sets `compileRemarks` in the configuration of the build.
`optimizeFcProgram` in `Aihc.Cli.Install.Backend` is the one function that runs the passes of a unit.
It sets the switch, and it writes the remark file of the unit after the last pass.

`--remarks` applies to the units that the user named, as `--keep-core` does.
A dependency in the store gets no remark file, so the build does not compile the dependencies again.
The option is a part of the key of a unit.
Thus, a build with the option compiles the named units again if the last build did not have it.

A pass reports a miss only if these two conditions are true:

- The pass considered the transformation for this target.
- One named test failed.

If a pass never considered a site, the site gets no remark.
Without this rule, each call in the program would get a `missed` remark from each pass.

A pass keeps one remark for each combination of subject, target, and reason.
The values of the reason are a part of the combination.
`count` gives the number of sites with that combination.

Most decision functions change from `Maybe result` to `Either reason result`.
The caller makes a `missed` remark from the reason.

### The inliner

The inliner walks each value in rounds.
The remarks of a value come from these three sources:

- An `applied` remark comes from each walk that copies a callee into the value.
- A `missed` remark for a candidate comes from the last walk of the value. A later walk decides each site again, so its remarks replace the remarks of the walk before it.
- A `missed` remark for a callee that is not a candidate comes from the program at the end of the pass. The remark gives the first test that the callee fails.

A site in a copy that the simplifier makes and then discards gets no remark.
A value that the pass removes gets no remark.

## Output

Each unit has one file with the name `remarks.jsonl`, beside its other artifacts.
A unit is a module, or the merged program of an executable.
Examples are `.aihc-target/<target>/Main/remarks.jsonl` and `.aihc-target/<target>/lto/program/remarks.jsonl`.

The file is a JSON Lines file.
Each line is one JSON object.
The first line is a header with the unit and the optimization level:

```json
{"record":"header","schema":1,"unit":"program","level":"2"}
```

Each other line is one remark:

```json
{"record":"remark","unit":"program","pass":"inline grow [1]","phase":1,"step":14,"status":"missed","subject":"demo:Data.Foo:sumPairs","target":"demo:Data.Bar:step","reason":"growth-above-site-limit","detail":{"growth":140,"limit":100},"count":1}
{"record":"remark","unit":"program","pass":"inline grow [1]","phase":1,"step":14,"status":"applied","subject":"demo:Data.Foo:total","target":"demo:Data.Foo:add","reason":"inlined","detail":{"charge":"exempt","growth":4},"count":2}
{"record":"remark","unit":"Data.Foo","pass":"inline grow [1]","phase":1,"step":14,"status":"missed","subject":"demo:Data.Foo:total","target":"demo:Data.Bar:render","reason":"pragma-forbids","detail":{"phase":1,"pragma":"NOINLINE"},"count":1}
```

The keys of a line are in a fixed sequence.
The keys of `detail` are in alphabetical sequence.
The remarks are in the sequence of the passes.
In one pass, they are in the sequence of the subject names, and then of the target names.
Thus, two runs on the same input give the same file.

The numbers in these examples are not real.

JSON Lines is the correct format for an AI agent:

- `grep` finds each remark of a function, and the line that it prints is complete.
- `jq` filters and counts without a special tool.
- A line needs no context from other lines, so an agent can read a part of the file.

Each key is a full word, and each reason code is a short English phrase.
An agent can then read a line without this page.

`Aihc.Fc.Remark` writes the lines, and it has no JSON library.
`aihc-dev` reads them with a JSON library.

## Commands

### `aihc build --remarks`

`aihc build`, `aihc test`, and `aihc install` have the option `--remarks`.
It writes the remark file of each unit that the user named.
Use it together with `-O1`, `-O2`, or `-Os`.

### `aihc-dev remarks`

`aihc-dev remarks [PATH]` prints the remarks that a build wrote.
`PATH` is a build root, a directory of a store, or one remark file.
The default is `.aihc-target`.
The command reads each `remarks.jsonl` file below a directory.

These options select the remarks to print:

| Option | Effect |
| --- | --- |
| `--package NAME` | Keep the remarks of the subjects of this package, such as `exe` or `containers`. |
| `--module NAME` | Keep the remarks of the subjects of this module, such as `Main`. |
| `--subject NAME` | Keep the remarks of this subject. |
| `--target NAME` | Keep the remarks about this target. |
| `--status STATUS` | Keep the remarks with this status. |
| `--pass NAME` | Keep the remarks of this pass. `inline grow` selects each phase of that pass. |
| `--reason CODE` | Keep the remarks with this reason code. |
| `--summary` | Print the number of sites for each pass, status, and reason. |
| `--json` | Print the remarks as JSON Lines. The default is one text line for each remark. |

You can use each filter option again to add a value.

A `NAME` of a subject or a target is a full name, such as `exe:Main:go`.
It can also be the end of a full name after a colon, such as `Main:go` or `go`.

The text line has the subject, the position and the name of the pass, the status, the target, the reason code, and the detail:

```text
demo:Data.Foo:sumPairs: pass 14, inline grow [1]: missed demo:Data.Bar:step: growth-above-site-limit (growth 140, limit 100)
```

A plan can run a pass of one name more than one time.
The position of the pass in the plan tells the runs apart.
A remark for more than one site ends with the number of its sites.

An agent starts with `--summary` to find the largest groups of misses.
Then, it uses `--subject` for the function that it examines.

### `aihc-dev fc-passes`

`aihc-dev fc-passes` runs the System FC passes of a level on core files that a build kept.
It is for work on one pass with a fixed input.
It has two remark options:

| Option | Effect |
| --- | --- |
| `--remarks FILE` | Write the remarks of the passes to `FILE`. |
| `--remarks-for NAME` | Keep only the remarks whose subject or target is `NAME`. You can use the option again to add a name. |

With one core file of a library, each call of a value of a different module gets a `no-body` remark.
Give the command all core files of the program.

## Reason codes

These tables give the first reason codes of each pass.
The implementation of a pass can add codes.
A code does not change its meaning after a release of the schema.

### Inliner

The target is the callee.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `applied` | `inlined` | `charge`, `growth` | The pass copied the callee at the site. `growth` is the growth that the pass expected. `charge` is `exempt` if the copy was free of the allowance of the subject, and `allowance` if not. |
| `missed` | `no-body` | | The program has no body for the callee. |
| `missed` | `pragma-forbids` | `phase`, `pragma` | The pragma of the callee permits no copy in this phase. |
| `missed` | `loop-breaker` | | The callee breaks a recursive group, so the pass does not copy it. |
| `missed` | `dictionary-function` | | The callee builds a class dictionary. A copy would build the dictionary again at each evaluation. |
| `missed` | `not-a-function` | | The body of the callee is not a function and not a trivial value. |
| `missed` | `diverges-above-limit` | `limit`, `size` | The callee diverges, and its size is above the limit for such a value. |
| `missed` | `callee-above-limit` | `limit`, `size` | The callee has no `INLINE` pragma, and its size is above the callee limit. |
| `missed` | `not-reducing` | | The callee is in a recursive group. The pass copies it only at a site that gives a known constructor to a parameter that the callee examines, and this site does not. |
| `missed` | `keeps-loop` | | The callee has a local loop, and the site gives it nothing known. |
| `missed` | `boring-lazy-field` | | The site is in a lazy constructor field, and it has no known argument. |
| `missed` | `growth-above-site-limit` | `growth`, `limit` | The expected growth of the copy is above the limit for one site. |
| `missed` | `growth-above-allowance` | `allowance`, `growth` | The expected growth is above the growth that the subject can still use. |
| `missed` | `context-above-allowance` | `allowance`, `extra`, `growth` | The copy would multiply its context. `extra` is that growth, and it is above the allowance. |

The first seven `missed` reasons are for a callee that is not a candidate.
The other reasons are for one site of a candidate.

### Rewrite rules

The target is the rule.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `applied` | `rule-fired` | | The rule changed the site. |
| `missed` | `rule-not-active` | `activation`, `phase` | The left side of the rule matches the site, but the rule is not active in this phase. |

A rule whose left side does not match gets no remark.

### Worker/wrapper

The target is the function, a parameter of the function, or the result of the function.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `applied` | `split` | `worker`, `unboxed`, `absent` | The function got a worker. The detail gives the parameters that the worker takes as fields and the parameters that it does not take. |
| `applied` | `result-unboxed` | `constructor` | The worker returns the fields of its result. |
| `missed` | `pragma-forbids` | `pragma` | The function has a `NOINLINE` pragma, or it has an `INLINE` pragma in the first run. |
| `missed` | `named-by-rule` | `rule` | A rewrite rule names the function. |
| `missed` | `lambda-shape` | | The lambdas of the function do not have the shape that the pass can split. |
| `missed` | `parameter-lazy` | `demand` | The function does not always evaluate the parameter. |
| `missed` | `parameter-not-product` | `type` | The type of the parameter does not have exactly one constructor. |
| `missed` | `parameter-used-whole` | | The body uses the parameter as a full value, so the worker would build the box again. |
| `missed` | `too-many-arguments` | `arguments`, `limit` | The worker would take more arguments than the limit. |
| `missed` | `result-not-constructed` | | A tail of the function is not a constructor of a product. |

### Specialisation

The target is the function that a call names.
These codes are for the local pass, the top-level pass, and the super specialisation pass.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `applied` | `specialised` | `copy`, `dictionaries` | The call now names a copy for these dictionaries. |
| `missed` | `no-body` | | The program has no body for the function. |
| `missed` | `no-dictionary-parameter` | | The function has no dictionary in its static prefix. |
| `missed` | `in-recursive-group` | `group` | The function is in a recursive group of more than one value. |
| `missed` | `prefix-changes` | `parameter` | A recursive call gives a different type or dictionary for a parameter of the prefix. |
| `missed` | `prefix-not-applied` | | A call does not give all of the static prefix. |
| `missed` | `argument-not-constant` | `parameter` | The dictionary argument is a parameter of the caller or a local value that cannot move. |
| `missed` | `above-copy-limit` | `copies`, `limit` | The calls give more different prefixes than the limit. |
| `missed` | `above-growth-limit` | `growth`, `limit` | The copy would make the program larger than the growth limit permits. |

### Call patterns

The target is a parameter of the local loop.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `applied` | `pattern-specialised` | `constructor` | The loop now takes the fields of the constructor in place of the parameter. |
| `missed` | `no-constructor-argument` | | No recursive call gives a constructor for the parameter. |
| `missed` | `parameter-used-whole` | | The body uses the parameter as a full value. |

### Demand analysis

The target is a parameter or a local value.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `analysis` | `demand` | `demand` | The demand that the analysis found. |

Only a filter that names the subject gets these remarks, because each parameter of the program has one.

## Limits

- The remarks are for one run of the passes on one program. A value that another module declares has remarks in that module only.
- A dependency in the store gets no remark file. At level 1, a remark about a call of a dependency is in the file of the caller only.
- A `no-body` remark does not say why the interface offered no body. A later stage records that reason.
- A pass after System FC writes no remarks in the first stages. An example is the points-to analysis of GRIN.
- In stage 1, only the inliner passes write remarks. The `simplify` pass and the call pattern pass also copy local functions, and they write no remarks.

## Stages

| Stage | Content |
| --- | --- |
| 1 | The remark type, the switch, the JSON Lines output, the build option, the two `aihc-dev` commands, and the remarks of the inliner. This stage is complete. |
| 2 | The remarks of the specialisation passes, of the worker/wrapper pass, and of the call pattern pass. |
| 3 | The remarks of the rewrite rules and of the demand analysis. |
| 4 | The reason that an interface offers no body, the declaration spans, the remarks of the GRIN passes, and a remark view in `aihc-dev explore`. |

A fixture of the System FC golden harness can have the key `remarks: true`.
Then, the fixture pins the text lines of the remarks of its passes, and not the optimized program.
Each stage adds such fixtures for the reason codes that a small program can give.
