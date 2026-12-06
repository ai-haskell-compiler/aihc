# Ticky counters

Ticky counters count how many times each function of a program runs.
Use them to find the functions that run the most.
Use them also to compare two versions of a program, or two versions of the compiler.

The counts are exact.
They do not depend on the time, on the load of the machine, or on the number of capabilities.

## Build a program with ticky counters

Add `--ticky` to `aihc build`:

```bash
aihc build Main.hs --ticky -O1 --output prog
```

The compiler adds the counters to each module of the program.
It also adds them to the dependencies and to the core libraries.
The store keeps these packages apart from the packages of a normal build.
Thus, the first build with `--ticky` compiles the dependencies again.

Only the POSIX targets support `--ticky`.
`aihc build` refuses the option for `wasm32-wasip3`.

## Run the program

Run the program as usual:

```bash
./prog
```

When the program stops, it writes the counts to a JSON file.
The default file is the name of the program with `.ticky.json` added, in the current directory.
For the program above, the file is `prog.ticky.json`.

To write the counts to a different file, set `AIHC_TICKY`:

```bash
AIHC_TICKY=counts.json ./prog +RTS -N4 -RTS
```

## Read the report

The report gives each function that ran one or more times.
The function that ran the most comes first.

```json
{"version": 1, "rows": 4, "functions": [
  {"name": "exe:Main:$$wloop", "entries": 1000004},
  {"name": "exe:Main:$$wloop_cont", "entries": 1000000},
  {"name": "exe:Main:$step", "entries": 1000000},
  {"name": "exe:Main:$step_cont", "entries": 500000}]}
```

| Field | Meaning |
| --- | --- |
| `version` | The version of the file format. |
| `rows` | The number of counter rows: one for each capability. |
| `functions` | One object for each function that ran. |
| `name` | The name of the function: the package, the module, and the function, with a colon between them. |
| `entries` | The number of times that the function started. |

The names are the names of the optimized program, not the names of the source.
These rules help you find the source of a name:

- Each function name starts with `$`.
  For example, `$step` is the function `step`.
- A name that starts with `$$w` is the worker of a function after the optimizer split it.
  For example, `$$wloop` is the worker of `loop`.
- A name with `_cont` in it is a continuation of a function, for example `$step_cont_2`.
  The compiler makes a continuation for the code after an evaluation or a call.
  Thus, one Haskell function can have more than one name in the report.
- The compiler keeps only one of two functions that have the same code.
  Then the report gives the sum of the two under one name.

## Examples

Show the ten functions that ran the most:

```bash
jq -r '.functions[:10][] | "\(.entries)\t\(.name)"' prog.ticky.json
```

Show the counts of one module:

```bash
jq -r '.functions[] | select(.name | startswith("exe:Main:")) | "\(.entries)\t\(.name)"' prog.ticky.json
```

## Compare two reports

Use `aihc-dev ticky-diff` to compare the reports of two builds.
For example, compare a program that two versions of the compiler built:

```bash
aihc-dev ticky-diff before.ticky.json after.ticky.json
```

The command gives one row for each function, with these columns:

| Column | Meaning |
| --- | --- |
| `before` | The count in the first report. |
| `after` | The count in the second report. |
| `change` | The count in the second report minus the count in the first report. |
| `%` | The change as a percentage of the count in the first report. |
| `share` | The change as a percentage of the total change. |
| `function` | The name of the function. |

The row with the largest change comes first, whether the change is an increase or a decrease.
The last line gives the totals of the two reports.

The compiler gives a number to some functions in the order that it makes them.
Examples are `$go_cont_2`, `$f_closure_73`, `f$float$8`, and `$sinsert_0`.
A small change of the compiler can change these numbers.
Thus the command joins the functions of the two reports in two levels:

1. The command joins two functions that have the same name.
2. The command removes the creation numbers from each name to make a key.
   When the names of a key are not the same in the two reports, one row gives the sum of all the names of the key.
   This row shows the key and the number of names in each report, for example `$go_cont [3 -> 4 names]`.

A function that has a key in only one report is unmatched.
One line for each report gives the number and the sum of the unmatched functions.
Thus the totals include each function.

These options change the output:

| Option | Effect |
| --- | --- |
| `--top N` | Show the `N` rows with the largest change. The default is 30. `--top 0` shows all rows. |
| `--prefix TEXT` | Keep only the functions whose name starts with `TEXT`, for example `exe:Main:` or `text:Data.Text:`. Use the option again to keep more prefixes. |
| `--markdown` | Print a Markdown table. Paste it into the description of a pull request. |
| `--unmatched` | Show each unmatched function on its own line. |
| `--counter NAME` | Compare the counter `NAME`. The default is `entries`, the only counter at this time. |

## Cost and limits

- A program with ticky counters runs more slowly.
  A program with many small functions can run about two times the instructions.
  Do not measure the time of such a program.
  Measure the time of a normal build.
- The executable is larger, because it holds the counters and the name of each function.
- The counts are exact with each number of capabilities.
  Each capability writes its own counter row, and the report adds up the rows.
- The number of rows is the number of capabilities when the first counter starts.
  The program cannot increase the number of capabilities after that.
- The counters count only the entries of functions.
  They do not count allocation or calls.
