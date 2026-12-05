# Eventlog

A program that AIHC compiles can write an eventlog.
The eventlog is a binary file that records the events of a run on a time line.
Examples are the collections, the threads on each capability, and the markers that the program writes.
The file has the format of the GHC eventlog.
Thus, the GHC tools can read it, for example `ghc-events`, ThreadScope, and eventlog2html.

## Write an eventlog

Give the RTS option `-l` to the program:

```bash
./main +RTS -l -RTS
```

The program writes the file `main.eventlog` in the current directory.
The name of the file is the program name with `.eventlog` added.
To write a different file, use the option `-ol<file>`:

```bash
./main +RTS -l -olrun-1.eventlog -RTS
```

Give `-N` to see the work of more than one capability:

```bash
./main +RTS -l -N4 -RTS
```

The program writes the file when it exits.
If the program stops because of a runtime failure, the file can be incomplete.

## Read an eventlog

Use `ghc-events` to show each event as one line of text:

```bash
nix shell nixpkgs#haskellPackages.ghc-events -c ghc-events show main.eventlog
```

The output starts with the event types.
Then, it shows the events in time order.
Each event starts with its time in nanoseconds since the start of the program:

```text
129000: cap 0: running thread 1
129000: cap 0: starting GC
132000: cap 0: finished GC
1191000: cap 0: marker: start
1257000: cap 0: migrating thread 5 to cap 1
1286000: cap 1: running thread 5
```

`ghc-events show threads` and `ghc-events show caps` sort the events by thread and by capability.
`ghc-events validate threads` checks that the thread events agree with each other.

## Event classes

`-l` records all event classes.
To record fewer classes, give a list of classes after `-l`, as in GHC.
A letter adds its class.
A minus sign before a letter removes its class.
The list starts from all classes.

| Class | Events |
| --- | --- |
| `s` | The scheduler: a thread starts, runs, stops, or moves to a different capability. |
| `g` | The collector: a collection starts and ends, its statistics, and the heap size. |
| `u` | The user events: the messages and markers of `Debug.Trace`. |
| `a` | All classes. |

For example, `-l-s` records the collector and the user events, but not the scheduler.
Use it to make the file smaller when a program has many threads.

The runtime accepts the GHC classes `p`, `f`, `T`, and `n`, but it has no events for them.
An unknown class stops the program with an error.

## Mark the parts of a program

Use the functions of `Debug.Trace` to write your own events:

| Function | Event |
| --- | --- |
| `traceMarkerIO :: String -> IO ()` | A marker. A viewer shows a marker as a line on the time line. |
| `traceMarker :: String -> a -> a` | A marker, when the result is evaluated. |
| `traceEventIO :: String -> IO ()` | A message. |
| `traceEvent :: String -> a -> a` | A message, when the result is evaluated. |
| `flushEventLog :: IO ()` | Write the events in memory to the file now. |

```haskell
import Debug.Trace (traceMarkerIO)

main :: IO ()
main = do
  traceMarkerIO "parse"
  input <- parseInput
  traceMarkerIO "solve"
  print (solve input)
```

Without `-l`, these functions do nothing.
The program does not encode the text of a message when the eventlog does not record user events.

## Events

The eventlog has these events:

| Class | Events |
| --- | --- |
| Always | The capability set, the runtime name, the program arguments, the process IDs, the wall clock time, each capability, and the heap parameters. |
| `s` | `CREATE_THREAD`, `RUN_THREAD`, `STOP_THREAD`, and `MIGRATE_THREAD`. |
| `g` | `GC_START`, `GC_END`, `GC_STATS_GHC`, `HEAP_ALLOCATED`, `HEAP_SIZE`, and `HEAP_LIVE`. A collection that stops all capabilities also has `REQUEST_PAR_GC` and `GC_GLOBAL_SYNC`. |
| `u` | `USER_MSG` and `USER_MARKER`. |

## Differences from GHC

The AIHC runtime is not the GHC runtime.
Thus, some events have a different meaning:

- A collection on one capability shows only on that capability.
  A collection that stops all capabilities shows on the capability that leads it.
- `GC_STATS_GHC` gives the generation of the collection: 0 for the nursery, 1 for gen1, and 2 for a full collection.
  The collector copies on one thread.
  The event gives no slop and no fragmentation bytes.
- `HEAP_SIZE` is the live bytes and the nurseries of all capabilities.
- A thread that waits for IO stops with the status `ThreadBlocked`.
- A thread ID is the low 32 bits of the thread number.
- The eventlog has no spark, task, heap profile, or ticky events.
- The runtime does not accept the GHC options `-v` (events to standard error) and `--eventlog-flush-interval`.
  As with each unknown RTS option, the program stops with an error.

!!! note
    The `wasm32-wasip3` target has no eventlog.
    On that target, the option `-l` stops the program with an error.
