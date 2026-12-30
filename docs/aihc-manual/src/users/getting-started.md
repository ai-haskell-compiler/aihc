# Getting started

This page shows how to build the compiler and how to compile a first program.

## Requirements

This page builds the compiler from source.

The repository has a Nix flake.
The flake gives a development environment with the released `aihc`, Clang, and the other tools.
The released `aihc` builds the compiler from source.
Install [Nix](https://nixos.org/download/) and enable flakes.

## Build the compiler

Clone the repository and enter the development environment:

```bash
git clone https://github.com/ai-haskell-compiler/aihc.git
cd aihc
nix develop
```

Build the `aihc` executable:

```bash
aihc build aihc --locked -O1 --executable aihc -o .aihc-target/bin
```

The executable is `.aihc-target/bin/aihc`.
Put its directory on your `PATH`.
This build reads the core libraries and its runtime files from the `core-libs` directory of the checkout.
It looks for that directory in the current directory and in each parent directory.
To use the executable in a different directory, set `AIHC_CORE_LIBS_ROOT` to the checkout.
A release executable contains these files, and it needs no checkout.

## Build a program

Write a main module:

```haskell title="Main.hs"
module Main (main) where

main :: IO ()
main = putStrLn "Hello from AIHC"
```

Build the program:

```bash
aihc build Main.hs --output hello
./hello
```

The first build installs the core libraries into the AIHC store.
This step takes several minutes.
The next builds use the stored libraries.

## Build a Cabal package

`aihc build` accepts a local package directory or a Hackage package name:

```bash
aihc build ./my-package
aihc build hlint-3.10
```

AIHC builds each executable of the package.
It solves the dependency plan and writes it to `aihc.lock`.
See [Command line](command-line.md) for the options.

## Select a target

AIHC compiles to these targets:

| Target | Description |
| --- | --- |
| `apple-arm64` | Native code for macOS on ARM64. |
| `linux-amd64` | Native code for Linux on AMD64. |
| `linux-arm64` | Native code for Linux on ARM64. |
| `llvm` | LLVM IR, compiled with Clang. |
| `wasm32-wasip3` | WebAssembly with the WASI preview 3 interface. |

The default target is the native target of the host.
Use `--target` to select a different target:

```bash
aihc build Main.hs --target wasm32-wasip3 --output hello.wasm
```
