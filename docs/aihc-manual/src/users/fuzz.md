# Fuzz a program

A fuzzer makes many inputs and gives each of them to a program.
It keeps the inputs that make the program fail.

`aihc fuzz` uses the coverage of the program to select its inputs.
The compiler puts counters into the code of the program.
When an input uses a new part of the code, the fuzzer keeps the input.
Then, it changes the input to go further into the code.

## Write a target

A target is an executable that reads one input from its standard input.
A run fails in these conditions:

- The exit code is not 0, for example because of an exception that the program does not catch.
- A signal stops the program.
- The program uses more CPU time than the limit.
- The program uses more heap than the limit.

This target makes sure that a parser does not raise an exception:

```haskell
module Main (main) where

import Control.DeepSeq (rnf)
import Control.Exception (evaluate)
import Data.ByteString qualified as BS
import Data.Text.Encoding (decodeUtf8Lenient)
import My.Parser (parse)

main :: IO ()
main = do
  source <- decodeUtf8Lenient <$> BS.getContents
  evaluate (rnf (parse source))
```

Evaluate the full result, as `rnf` does.
Without this step, an exception can stay in a part that the program does not evaluate.

To find an incorrect result, compare the result with the correct result, and call `error` when they are different.

## Run the fuzzer

```bash
aihc fuzz exe:my-target --seeds test/inputs --dictionary words.dict
```

The command builds the executable and fuzzes it until you press Ctrl-C.
It shows the progress each five seconds, and each new failure at once.
It also shows the progress while it runs the first inputs and while it does `--cull`.
The exit code is 1 when the run found a failure.

| Option | Meaning |
| --- | --- |
| `--directory DIR` | Keep the corpus in `DIR/corpus` and the failures in `DIR/failures`. The default is `.aihc-fuzz/NAME`. |
| `--seeds PATH` | Use the file `PATH`, or each file below the directory `PATH`, as a first input. |
| `--dictionary FILE` | Put the tokens of `FILE` into the inputs. |
| `--random-seed N` | Start the random numbers with `N`. |
| `--jobs N` | Run `N` programs at the same time. |
| `--runs N` | Stop after `N` mutated inputs. |
| `--max-time SECONDS` | Stop after this time. |
| `--timeout MS` | The limit of the CPU time of one run. The default is 2000. |
| `--memory MIB` | The limit of the heap of one run. The default is 1024. |
| `--max-length BYTES` | The largest length of an input. The default is 4096. The fuzzer cuts a longer file, see [Long files](#long-files). |
| `--cull` | Remove the files that the corpus does not need, and do not fuzz. |

The command also has the options of `aihc build`.
It accepts `-O0` and `-O1`, and not `--lto` or `--profile`.
The target must be the host.

The Cabal flag `fuzz` of the package `aihc` controls the fuzzer, and it is on by default.
If you build `aihc` with the flag off, `aihc fuzz --help` shows the options, but `aihc fuzz` fails with a message.

The compiler puts counters only into the local packages.
Code of Hackage packages and of the core libraries gets no counters.
To also count in a dependency, add its source directory to `cabal.project`.

### Failures

Each file in `DIR/failures` is one input that fails.
The file with the added extension `.txt` tells how the program failed and what it wrote to the standard error stream.
It keeps the first 64 KiB of that text.
The fuzzer removes the bytes that the failure does not need.
It does not do this for a timeout.

The executable with the counters is a usual program.
Thus, give it the file to see the failure again:

```bash
my-target < .aihc-fuzz/my-target/failures/2f1d0c3b9a586e47
```

The fuzzer saves one input for each different failure.
Two failures are the same when their messages are the same without the numbers.

A timeout, and a signal without a message, have no text that identifies the defect.
The fuzzer saves such a failure when it uses an edge that no earlier failure of this type used.
Thus, it finds two different endless loops.
It can also save more than one input for one loop, if the inputs use different code before the loop.
The fuzzer keeps a maximum of 20 of these failures in the directory, and it writes a warning when there are more.

### Corpus

The corpus is the set of inputs that together have all the coverage.
A subsequent run starts with these files.
You can add a file to the directory, and you can remove one.

The corpus gets larger with each run.
Use `--cull` to keep only the files that the coverage needs:

```bash
aihc fuzz exe:my-target --cull
```

### Long files

If a seed or a file of the corpus is longer than `--max-length`, the fuzzer uses only the start of the file.
It writes a warning with the number of these files, and it does not change them.
For many programs, such as a parser, a cut file is not a correct input.
Thus, set `--max-length` to the length of your longest seed or more.

### Dictionary

Random bytes seldom make a full keyword.
A dictionary gives the fuzzer the tokens of the input language.
It has the format of an AFL dictionary, with one token on each line:

```text
# A comment
"module "
arrow="->"
"\x00\"\\"
```

### The same run again

The command writes the seed of the random numbers when it starts.
The same seed, first inputs, options, and executable give the same corpus and the same failures.
The number of jobs does not change the result.

Use `--runs` to stop at the same input.
`--max-time` stops at a different input in each run.
A program that uses the time, a thread, or a random number can also give a different result.

## How the fuzzer works

The fuzzer uses the methods of [AFL](https://lcamtuf.coredump.cx/afl/technical_details.txt).

**Edges.**
The code counts at the entry of each function and at each alternative of a `case`.
An edge is a pair of two such places that the program used one after the other.
A map of 1,048,576 counters has one byte for each edge.
Two edges can have the same counter.
The fuzzer then cannot see the difference between them, and it does not keep an input that only finds the second edge.
The number of these edges increases with the used part of the map, which the progress shows.
When 8% of the map is in use, approximately 4% of the edges are hidden in this way.

**Buckets.**
The fuzzer puts each count into one of eight buckets: 1, 2, 3, 4 to 7, 8 to 15, 16 to 31, 32 to 127, and 128 or more.
An input is novel when an edge has a bucket that the edge did not have before.
Then, the input goes into the corpus.

**Favored inputs.**
For each edge, the fuzzer finds the input that is the shortest and does the least work.
A small set of these inputs has all the edges.
These favored inputs get most of the runs.

**Mutations.**
The fuzzer changes bits, bytes, and numbers.
It deletes, copies, and inserts blocks.
It writes tokens of the dictionary, and it joins two inputs.

**Short inputs.**
A mutated input can be shorter than the input that it comes from and have the same coverage.
Then, it replaces this input.
Thus, the inputs become shorter without additional runs.

**Processes.**
The program starts one time.
It starts its runtime system and stops before the Haskell `main`.
Then, it makes a copy of its process for each input.
Thus, a run does not start the runtime system again.
A run also does not see the evaluated constants or the changed variables of an earlier run.
