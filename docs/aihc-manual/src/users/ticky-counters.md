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

Compare the reports of two builds:

```bash
jq -r '.functions[] | "\(.name)\t\(.entries)"' before.ticky.json | sort > before.txt
jq -r '.functions[] | "\(.name)\t\(.entries)"' after.ticky.json | sort > after.txt
diff before.txt after.txt
```

A change of the compiler can change the names of the functions.
Then a function can show as removed in one report and as added in the other.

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
