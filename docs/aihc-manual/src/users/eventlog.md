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

## Example: AIHC installs `text`

The `aihc` program is a Haskell program that AIHC compiles.
Thus, it can write an eventlog of its own work.
This example uses an `aihc` that AIHC built.
The command installs the `text` package into an empty store on 8 capabilities:

```bash
aihc install text --target apple-arm64 --store <store> +RTS -l -N8 -oltext.eventlog -RTS
```

The run took 241 seconds and wrote an eventlog of 87 MB.
`ghc-events show` gives 3.4 million lines.
The log has 1,535 threads, 566,148 collections, 7,236 stops for foreign calls, and 96 thread migrations.
`ghc-events validate threads`, `threadrun`, and `threadpool` accept the log.

The log starts with the process, the capabilities, and the heap parameters.
In the arguments, `<aihc>` and `<store>` replace the long paths of the run:

```text
84000: created capset 0 of type CapsetOsProcess
85000: capset 0: RTS version "AIHC rts"
85000: capset 0: args: ["<aihc>","install","text","--target","apple-arm64","--store","<store>"]
85000: capset 0: pid 63621
86000: capset 0: parent pid 63620
86000: capset 0: wall clock time 1796492640s 329415000ns (unix epoch)
86000: created cap 0
86000: assigned cap 0 to capset 0
...
86000: created cap 7
86000: assigned cap 7 to capset 0
86000: heap stats for heap capset 0: generations 3, 0 bytes max heap size, 4194304 bytes alloc area size, 32768 bytes mblock size, 32768 bytes block size
91000: cap 0: creating thread 1
92000: cap 0: running thread 1
```

After 1.43 seconds, `aihc` starts its worker threads.
The scheduler moves them to the other capabilities:

```text
1431066000: cap 0: migrating thread 3 to cap 1
1431110000: cap 1: migrating thread 5 to cap 2
1431156000: cap 2: migrating thread 7 to cap 3
```

Each capability collects its nursery without the other capabilities.
A full collection stops all capabilities.
In this full collection, the live data goes down from 33 MB to 7 MB in 18.5 ms:

```text
1481516000: cap 0: live data in heap capset 0: 33131024 bytes
1482310000: cap 0: requesting parallel GC
1482310000: cap 0: all caps stopped for GC
1482310000: cap 0: starting GC
1500825000: cap 0: finished GC
1500825000: cap 0: GC stats for heap capset 0: generation 2, 118064 bytes copied, 0 bytes slop, 0 bytes fragmentation, 1 par threads, 118064 bytes max par copied, 118064 bytes total par copied, 118064 bytes balanced par copied
1500825000: cap 0: allocated on heap capset 0: 2185998720 total bytes till now
1500825000: cap 0: size of heap capset 0: 40683536 bytes
1500825000: cap 0: live data in heap capset 0: 7129104 bytes
```

This part of the log shows the threads at 1.70 seconds.
The block shows only the thread events.
The collection events between them are not shown:

```text
1701203000: cap 1: running thread 8
1701229000: cap 1: stopping thread 8 (blocked on an MVar)
1701281000: cap 3: running thread 4
1702586000: cap 0: running thread 2
1702728000: cap 0: stopping thread 2 (blocked on an MVar)
1705914000: cap 1: running thread 8
1706917000: cap 0: running thread 2
1709616000: cap 4: stopping thread 10 (making a foreign call)
```

Thread 10 makes a safe foreign call on capability 4.
During the call, the capability can run a different thread.
When the call returns at 1.72 seconds, the log shows `running thread 10` again.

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
| Always | The capability set, the runtime name, the program arguments, the process IDs, the wall clock time, each capability, and the heap parameters. A program built with `--info-table-map` also has one `IPE` event for each info table. |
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
- A thread that makes a safe foreign call stops with the status `ForeignCall`.
- A thread ID is the low 32 bits of the thread number.
- The eventlog has no spark, task, heap profile, or ticky events.
- The runtime does not accept the GHC options `-v` (events to standard error) and `--eventlog-flush-interval`.
  As with each unknown RTS option, the program stops with an error.

!!! note
    The `wasm32-wasip3` target has no eventlog.
    On that target, the option `-l` stops the program with an error.
