# Optimization remarks design

This page gives the design of optimization remarks in AIHC.
An optimization remark is a structured record of one decision of an optimization pass.
It tells you which transformation a pass applied, which transformation it did not apply, and the reason.

All of this page is a plan.
The compiler does not write remarks at this time.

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
Only `aihc-dev` writes them.
The `aihc` commands do not get a remark option in this design.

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
Examples are `decideSite` in `Aihc.Fc.Simplify`, `splitFunction` in `Aihc.Fc.WorkerWrapper`, and `specialiseLoop` in `Aihc.Fc.CallPattern`.

## The remark record

The module `Aihc.Fc.Remark` declares the remark type.
A remark has these fields:

| Field | Content |
| --- | --- |
| `pass` | The name of the pass, as `passName` gives it. An example is `inline grow`. |
| `phase` | The phase of the pass, if the pass has a phase. |
| `step` | The position of the pass in the pass plan. The first pass has the number 0. |
| `status` | `applied`, `missed`, or `analysis`. |
| `subject` | The top-level value that contains the site. |
| `local` | The local function that contains the site, if there is one. |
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
Only the output function changes a reason into its code and its sentence.

### Names

A subject and a target are fully qualified names: the package, the module, and the name.
This is the format that the ticky reports use, such as `text:Data.Text:append`.

A pass can make a new top-level value from a source value.
Examples are a worker (`$w`) and a specialised copy (`$s`).
A remark on such a value has the key `parent` with the name of the source value.
Thus, a filter on a source function also finds the remarks on its workers and its copies.

### Locations

A remark has no source line in the first stages.
The subject name and the target name identify the site.
If the subject has more than one site with the same target and the same reason, the sites share one remark, and `count` gives their number.

A later stage puts the source span of the declaration on each top-level value.
Then, a remark also gives the file and the line of its subject.
An expression does not get a source span.
A span on each expression uses memory, and each rewrite must then keep it correct.

## Collection

`PassEnv` gets a remark filter.
`PassReport` gets a list of remarks.

The default filter accepts nothing.
With this filter, a pass builds no remark.
Thus, the remarks cannot change the program that the compiler makes, and they cannot make the compiler slower.

A filter selects remarks by subject, by pass, and by status.
A pass asks the filter before it builds a remark.

A pass reports a miss only if these two conditions are true:

- The pass considered the transformation for this target.
- One named test failed.

If a pass never considered a site, the site gets no remark.
Without this rule, each call in the program would get a `missed` remark from each pass.

The inliner examines the same site in each round.
A pass keeps one remark for each combination of subject, local function, target, status, and reason.
It adds to `count` when the same combination occurs again in the same pass.

Most decision functions change from `Maybe result` to `Either reason result`.
The caller makes a `missed` remark from the reason.

## Output

The output is a JSON Lines file.
Each line is one JSON object.
The first line is a header:

```json
{"record":"header","schema":1,"level":"O2","inputs":["Data/Foo.core"]}
```

Each other line is one remark:

```json
{"record":"remark","pass":"inline grow","phase":1,"step":14,"status":"missed","subject":"demo:Data.Foo:sumPairs","target":"demo:Data.Bar:step","reason":"growth-above-site-limit","detail":{"growth":140,"limit":60},"count":1}
{"record":"remark","pass":"worker wrapper","step":9,"status":"missed","subject":"demo:Data.Foo:scale","target":"parameter 2 (factor)","reason":"parameter-lazy","detail":{"demand":"lazy"},"count":1}
{"record":"remark","pass":"specialise top","step":11,"status":"applied","subject":"demo:Data.Foo:total","target":"base:Data.Foldable:sum","reason":"specialised","detail":{"copy":"demo:Data.Foo:$ssum1","dictionaries":["base:Data.Foldable:$fFoldableList","base:GHC.Num:$fNumInt"]},"count":2}
```

The remarks are in the sequence of the passes.
In one pass, they are in the sequence of the subject names.
Thus, two runs on the same input give the same file.

The numbers in these examples are not real.

JSON Lines is the correct format for an AI agent:

- `grep` finds each remark of a function, and the line that it prints is complete.
- `jq` filters and counts without a special tool.
- A line needs no context from other lines, so an agent can read a part of the file.

Each key is a full word, and each reason code is a short English phrase.
An agent can then read a line without this page.

The remarks do not go into the store.
The content of the store stays the same with and without remarks.

## Commands

`aihc-dev fc-passes` runs the System FC passes of a level on a core file.
It gets two options:

| Option | Effect |
| --- | --- |
| `--remarks FILE` | Write the remarks of the passes to `FILE`. |
| `--remarks-for NAME` | Keep only the remarks whose subject, parent, or target is `NAME`. You can use the option again to add a name. |

Without `--remarks-for`, the command writes all remarks.

A new command, `aihc-dev remarks`, reads a remark file and answers a question.

| Option | Effect |
| --- | --- |
| `--subject NAME` | Keep the remarks of this subject and of the values that have it as a parent. |
| `--target NAME` | Keep the remarks about this target. |
| `--status STATUS` | Keep the remarks with this status. |
| `--pass NAME` | Keep the remarks of this pass. |
| `--summary` | Print the number of remarks for each pass, status, and reason. |
| `--json` | Print the remarks as JSON Lines. The default is one sentence for each remark. |

The sentence form is for a quick answer:

```text
demo:Data.Foo:sumPairs: inline grow [1] did not inline demo:Data.Bar:step: growth 140 is above the site limit 60
```

An agent starts with `--summary` to find the largest groups of misses.
Then, it uses `--subject` for the function that it examines.

## Reason codes

These tables give the first reason codes of each pass.
The implementation of a pass can add codes.
A code does not change its meaning after a release of the schema.

### Inliner

The target is the callee.

| Status | Reason | Detail | Meaning |
| --- | --- | --- | --- |
| `applied` | `inlined` | `growth`, `charge` | The pass copied the callee at the site. |
| `missed` | `no-body` | | The program has no body for the callee. The interface of its module did not offer one. |
| `missed` | `pragma-forbids` | `pragma`, `phase` | The pragma of the callee permits no copy in this phase. |
| `missed` | `loop-breaker` | | The callee breaks a recursive group, so the pass never copies it. |
| `missed` | `not-reducing` | | The pass copies this callee only at a site that reduces it, and this site does not. |
| `missed` | `growth-above-site-limit` | `growth`, `limit` | The expected growth of the copy is above the limit for one site. |
| `missed` | `growth-above-allowance` | `growth`, `allowance` | The expected growth is above the growth that the value can still use. |
| `missed` | `context-above-allowance` | `extra`, `allowance` | The copy would multiply its context, and that growth is above the allowance. |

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
- A `no-body` remark does not say why the interface offered no body. A later stage records that reason.
- A pass after System FC writes no remarks in the first stages. An example is the points-to analysis of GRIN.

## Stages

| Stage | Content |
| --- | --- |
| 1 | The remark type, the filter, the JSON Lines output, the two commands, and the remarks of the inliner. |
| 2 | The remarks of the specialisation passes, of the worker/wrapper pass, and of the call pattern pass. |
| 3 | The remarks of the rewrite rules and of the demand analysis. |
| 4 | The reason that an interface offers no body, the declaration spans, the remarks of the GRIN passes, and a remark view in `aihc-dev explore`. |

Each stage has one fixture for each reason code in the System FC golden harness.
The fixture is the smallest program that gives the remark.
