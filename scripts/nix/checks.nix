{
  projectHsPackages,
  sources,
  mkWasiSysroot,
  mkEditorGrammars,
  mkLirExtension,
  mkManual,
  mkAihcRelease,
  mkAihcCompiler,
}: pkgs: let
  # The aihc of this repository, built by the released aihc. It is null on a
  # system without a release. Then the packages that run aihc do not exist.
  aihcCompiler = mkAihcCompiler pkgs;
  wasmLd = pkgs.writeShellScriptBin "wasm-ld" ''
    exec ${pkgs.lld}/bin/wasm-ld "$@"
  '';
  wasmSysroot = mkWasiSysroot pkgs;
  examplesSource = sources.examplesSrc pkgs;
  # Reuse each source value across the target and package matrices.
  coreLibrariesSource = sources.coreLibrariesSrc pkgs;
  exampleSources = pkgs.lib.genAttrs allExampleNames (name: sources.exampleSrc name pkgs);
  exampleEntries = builtins.readDir "${examplesSource}/examples";
  allExampleNames = builtins.filter (
    name:
      exampleEntries.${name}
      == "directory"
      && builtins.pathExists "${examplesSource}/examples/${name}/Main.hs"
  ) (builtins.attrNames exampleEntries);
  # This example uses more than the temporary 100 MB heap limit.
  disabledExampleNames = ["unboxed-tail-recursion"];
  exampleNames = builtins.filter (name: !builtins.elem name disabledExampleNames) allExampleNames;
  # No example runs in the PR gate. The daily Nix Hackage Checks workflow
  # builds the examples-tests, wasip3-example-test, and hackage-checks
  # packages.
  # An example that names Hackage packages waits for the install chain of
  # those packages. These examples are in the hackage-checks package, with
  # the Hackage install matrix. The other examples are in the other two
  # packages. Those examples use only the core libraries.
  hackageExampleNames = builtins.filter (name: (exampleExtraHackagePackages.${name} or []) != []) exampleNames;
  coreExampleNames = builtins.filter (name: !builtins.elem name hackageExampleNames) exampleNames;
  # These examples check that Haskell threads run on several OS threads, or
  # they need the ticker. A wasm32-wasip3 program has one capability and no
  # ticker, so they do not run there. stm-retry-timer-wake needs a commit to
  # end an STM wait that has a timer. The wasm32-wasip3 host cannot stop a
  # timer that it started, so that example does not run there either.
  threadedExampleNames = ["busy-capability" "exceptions-async" "exceptions-async-workers" "fork-race" "no-duplicate" "parallel" "safe-foreign-calls" "stm-retry" "stm-retry-timer-wake" "thread-status" "workers"];
  # WASI has no call that duplicates a descriptor, so this example does not
  # run on wasm32-wasip3.
  descriptorExampleNames = ["system-io-duplicate"];
  # WASI has no signals, no raise, and no dup2, so these examples do not run
  # on wasm32-wasip3.
  signalExampleNames = ["signal-broken-pipe" "signal-interrupt"];
  # The wasm32-wasip3 host has no eventlog, so these examples do not run
  # there.
  eventlogExampleNames = ["eventlog" "eventlog-safe-calls"];
  wasip3CoreExampleNames = builtins.filter (name: !builtins.elem name (threadedExampleNames ++ descriptorExampleNames ++ signalExampleNames ++ eventlogExampleNames)) coreExampleNames;
  # The test C sources include the runtime headers by name, as the tests
  # compile them with the include directories of the aihc-rts package.
  cTidyCompilerFlags =
    [
      "-std=c11"
      "-Wall"
      "-Wextra"
      "-Wpedantic"
      "-Icore-libs/aihc-rts/native"
      # tooling/aihc-testing/cbits/foreign_call.c includes ffi.h.
      "-isystem"
      "${pkgs.libffi.dev}/include"
    ]
    ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
      "-isysroot"
      "${pkgs.apple-sdk}/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"
    ];

  mkSourceCheck = name: src: nativeBuildInputs: text:
    pkgs.runCommand name {
      inherit src nativeBuildInputs;
    } ''
      cd "$src"
      ${text}
      touch "$out"
    '';

  compilationModes = [
    {
      name = "incremental";
      flags = [];
    }
  ];
  nativeBackendBySystem = {
    "aarch64-darwin" = "apple-arm64";
    "x86_64-linux" = "linux-amd64";
  };
  nativeBackend = nativeBackendBySystem.${pkgs.stdenv.hostPlatform.system} or null;
  backends = ["llvm"] ++ pkgs.lib.optional (nativeBackend != null) nativeBackend;
  # The target aihc-base is built for. aihc-prim cross compiles freely -- it is
  # Haskell all the way down -- but aihc-base is only ever built for the
  # backend of the host, so nothing has to supply a C toolchain for a foreign
  # platform to build the core libraries.
  hostBackendTarget =
    if nativeBackend == null
    then "llvm"
    else nativeBackend;
  compilationMatrix = builtins.concatLists (
    map (backend: map (compilation: {inherit backend compilation;}) compilationModes) backends
  );
  wasip3CompilationModes = _exampleName: compilationModes;

  # The optional file max-peak-heap-bytes of an example holds one integer.
  # When the file is there, the run writes the runtime statistics to a file.
  # The test fails when peak_heap_bytes is above the integer. It also fails
  # when the statistics file or its peak_heap_bytes field is missing. The
  # wasm32-wasip3 runtime writes no statistics, so its test ignores the file.
  renderExampleTest = {
    backend,
    compilation,
  }: ''
    executable="$TMPDIR/$example_name-${backend}-${compilation.name}"
    actual_stdout="$executable.stdout"
    actual_stderr="$executable.stderr"
    timeout_stderr="$executable.timeout-stderr"
    statistics_file="$executable.statistics.json"
    run_directory="$executable.run"
    stdin_file=/dev/null
    if [[ -f "$example_directory/stdin" ]]; then
      stdin_file="$example_directory/stdin"
    fi
    example_args=()
    if [[ -f "$example_directory/args" ]]; then
      mapfile -t example_args < "$example_directory/args"
    fi
    expected_stderr="$empty_stderr"
    if [[ -f "$example_directory/stderr" ]]; then
      expected_stderr="$example_directory/stderr"
    fi
    expected_exit=0
    if [[ -f "$example_directory/exit" ]]; then
      expected_exit=$(<"$example_directory/exit")
    fi
    max_peak_heap_bytes=
    statistics_environment=()
    if [[ -f "$example_directory/max-peak-heap-bytes" ]]; then
      max_peak_heap_bytes=$(<"$example_directory/max-peak-heap-bytes")
      if [[ ! "$max_peak_heap_bytes" =~ ^[0-9]+$ ]]; then
        echo "Invalid maximum peak heap bytes for $example_name: $max_peak_heap_bytes" >&2
        exit 1
      fi
      rm -f "$statistics_file"
      statistics_environment=("AIHC_RTS_STATS=$statistics_file")
    fi
    if timeout --foreground --kill-after=5s 120s ${aihcExe} build "$source" \
      --target ${backend} \
      --store "$store" \
      --build-root "$TMPDIR/.aihc-target" \
      "''${package_flags[@]}" \
      ${pkgs.lib.escapeShellArgs compilation.flags} \
      --output "$executable"; then
      :
    else
      compile_exit=$?
      if [[ "$compile_exit" -eq 124 || "$compile_exit" -eq 137 ]]; then
        echo "Timed out compiling $example_name/${backend}-${compilation.name}" >&2
      else
        echo "Compiler failed for $example_name/${backend}-${compilation.name} with exit $compile_exit" >&2
      fi
      exit "$compile_exit"
    fi
    mkdir -p "$run_directory"
    if env "''${statistics_environment[@]}" timeout --foreground --kill-after=5s "$run_timeout" \
      bash -c 'run_directory=$1; executable=$2; stderr=$3; argv0=$4; shift 4; cd "$run_directory"; exec -a "$argv0" "$executable" +RTS -M100M -RTS "$@" 2> "$stderr"' \
      bash "$run_directory" "$executable" "$actual_stderr" "$example_name" "''${example_args[@]}" \
      < "$stdin_file" > "$actual_stdout" 2> "$timeout_stderr"; then
      actual_exit=0
    else
      actual_exit=$?
    fi
    if [[ "$actual_exit" -eq 124 || "$actual_exit" -eq 137 ]]; then
      echo "Timed out running $example_name/${backend}-${compilation.name}" >&2
      cat "$timeout_stderr" >&2
      exit 1
    fi
    if [[ "$expected_exit" == nonzero ]]; then
      if [[ "$actual_exit" -eq 0 ]]; then
        echo "Expected $example_name/${backend}-${compilation.name} to fail" >&2
        exit 1
      fi
    elif [[ "$expected_exit" =~ ^[0-9]+$ ]]; then
      if [[ "$actual_exit" -ne "$expected_exit" ]]; then
        echo "Expected $example_name/${backend}-${compilation.name} to exit with $expected_exit, got $actual_exit" >&2
        exit 1
      fi
    else
      echo "Invalid expected exit status for $example_name: $expected_exit" >&2
      exit 1
    fi
    diff --unified \
      --label "$example_name/stdout-expected" \
      --label "$example_name/stdout-${backend}-${compilation.name}" \
      "$expected_stdout" "$actual_stdout"
    diff --unified \
      --label "$example_name/stderr-expected" \
      --label "$example_name/stderr-${backend}-${compilation.name}" \
      "$expected_stderr" "$actual_stderr"
    if [[ -n "$max_peak_heap_bytes" ]]; then
      if [[ ! -f "$statistics_file" ]]; then
        echo "No runtime statistics file for $example_name/${backend}-${compilation.name}" >&2
        exit 1
      fi
      statistics=$(<"$statistics_file")
      peak_pattern='"peak_heap_bytes": *([0-9]+)'
      if [[ ! "$statistics" =~ $peak_pattern ]]; then
        echo "No peak_heap_bytes field in the runtime statistics of $example_name/${backend}-${compilation.name}:" >&2
        cat "$statistics_file" >&2
        exit 1
      fi
      peak_heap_bytes=''${BASH_REMATCH[1]}
      if (( 10#$peak_heap_bytes > 10#$max_peak_heap_bytes )); then
        echo "Peak heap of $example_name/${backend}-${compilation.name} is $peak_heap_bytes bytes, above the maximum of $max_peak_heap_bytes bytes" >&2
        exit 1
      fi
    fi
  '';

  renderWasip3ExampleTest = compilation: ''
    executable="$TMPDIR/$example_name-wasm32-wasip3-${compilation.name}.wasm"
    actual_stdout="$executable.stdout"
    actual_stderr="$executable.stderr"
    run_directory="$executable.run"
    stdin_file=/dev/null
    if [[ -f "$example_directory/stdin" ]]; then
      stdin_file="$example_directory/stdin"
    fi
    example_args=()
    if [[ -f "$example_directory/args" ]]; then
      mapfile -t example_args < "$example_directory/args"
    fi
    expected_stderr="$empty_stderr"
    if [[ -f "$example_directory/stderr" ]]; then
      expected_stderr="$example_directory/stderr"
    fi
    expected_exit=0
    if [[ -f "$example_directory/exit" ]]; then
      expected_exit=$(<"$example_directory/exit")
    fi
    if [[ -f "$example_directory/exit.wasm32-wasip3" ]]; then
      expected_exit=$(<"$example_directory/exit.wasm32-wasip3")
    fi
    if timeout --foreground --kill-after=5s 120s ${aihcExe} build "$source" \
      --target wasm32-wasip3 \
      --store "$store" \
      --build-root "$TMPDIR/.aihc-target" \
      "''${package_flags[@]}" \
      ${pkgs.lib.escapeShellArgs compilation.flags} \
      --output "$executable"; then
      :
    else
      compile_exit=$?
      if [[ "$compile_exit" -eq 124 || "$compile_exit" -eq 137 ]]; then
        echo "Timed out compiling $example_name/wasm32-wasip3-${compilation.name}" >&2
      else
        echo "Compiler failed for $example_name/wasm32-wasip3-${compilation.name} with exit $compile_exit" >&2
      fi
      exit "$compile_exit"
    fi
    preopen_paths=(.)
    if [[ -f "$example_directory/wasm-preopen-paths" ]]; then
      mapfile -t preopen_paths < "$example_directory/wasm-preopen-paths"
    fi
    run_root="$run_directory"
    case_index=0
    for path_case in "''${preopen_paths[@]}"; do
      read -r guest_path initial_cwd input_directory <<< "$path_case"
      run_directory="$run_root/$case_index"
      case_index=$((case_index + 1))
      mkdir -p "$run_directory"
      preopen_args=(--dir "$run_directory::$guest_path")
      path_args=()
      if [[ -f "$example_directory/wasm-preopen-paths" ]]; then
        path_args=(--read "''${input_directory:-$guest_path}")
        printf 'hello corpus\n' > "$run_directory/corpus.txt"
        mkdir -p "$run_directory/parent" "$run_directory/prefix"
        # The longer prefix must end at a path component boundary.
        preopen_args+=(--dir "$run_directory/prefix::$guest_path/corpus")
        # The selected directory must have the longest matching name.
        case "$guest_path" in
          /) ;;
          /*) preopen_args=(--dir "$run_directory/parent::/" "''${preopen_args[@]}") ;;
          .) ;;
          *) preopen_args=(--dir "$run_directory/parent::." "''${preopen_args[@]}") ;;
        esac
        if [[ -n "$initial_cwd" && "$initial_cwd" != - ]]; then
          preopen_args+=(-S "cwd=$initial_cwd")
        fi
      fi
      if timeout --foreground --kill-after=5s 30s wasmtime run -C cache=n -S cli -S http \
        "''${preopen_args[@]}" \
        --argv0 "$example_name" \
        "$executable" +RTS -M100M -RTS "''${example_args[@]}" "''${path_args[@]}" \
        < "$stdin_file" > "$actual_stdout" 2> "$actual_stderr"; then
        actual_exit=0
      else
        actual_exit=$?
      fi
      if [[ "$actual_exit" -eq 124 || "$actual_exit" -eq 137 ]]; then
        echo "Timed out running $example_name/wasm32-wasip3-${compilation.name}" >&2
        exit 1
      fi
      if [[ "$expected_exit" == nonzero ]]; then
        if [[ "$actual_exit" -eq 0 ]]; then
          echo "Expected $example_name/wasm32-wasip3-${compilation.name} to fail" >&2
          exit 1
        fi
      elif [[ "$expected_exit" =~ ^[0-9]+$ ]]; then
        if [[ "$actual_exit" -ne "$expected_exit" ]]; then
          echo "Expected $example_name/wasm32-wasip3-${compilation.name} to exit with $expected_exit, got $actual_exit" >&2
          echo "stdout:" >&2
          cat "$actual_stdout" >&2 || true
          echo "stderr:" >&2
          cat "$actual_stderr" >&2 || true
          exit 1
        fi
      else
        echo "Invalid expected exit status for $example_name: $expected_exit" >&2
        exit 1
      fi
      diff --unified \
        --label "$example_name/stdout-expected" \
        --label "$example_name/stdout-wasm32-wasip3-${compilation.name}" \
        "$expected_stdout" "$actual_stdout"
      if [[ "$expected_exit" != nonzero ]]; then
        diff --unified \
          --label "$example_name/stderr-expected" \
          --label "$example_name/stderr-wasm32-wasip3-${compilation.name}" \
          "$expected_stderr" "$actual_stderr"
      fi
      if [[ -f "$example_directory/wasm-preopen-paths" ]]; then
        test -f "$run_directory/corpus.txt"
      fi
    done
  '';

  # The compiler identity keys the store. Without this value, it is the hash
  # of the running executable, so the test suite, which links the compiler
  # library into its own executable, could not use a store that the aihc
  # executable built. Every compiler of one aihc derivation gets one identity.
  compilerIdentitySetup = ''
    export AIHC_COMPILER_IDENTITY=${aihcCompiler.aihc}
  '';

  aihcExe = pkgs.writeShellScript "aihc-with-memory-limit" ''
    ${compilerIdentitySetup}
    exec ${pkgs.lib.getExe' aihcCompiler.aihc "aihc"} +RTS -M4G -RTS "$@"
  '';

  unicode = import ./unicode.nix {inherit pkgs;};
  unicodeGenerated =
    pkgs.runCommand "aihc-unicode-generated" {
      nativeBuildInputs = [pkgs.diffutils];
    } ''
      generated="$TMPDIR/generated/GHC/Prim/Unicode.hs"
      UNICODE_VERSION=${unicode.version} ${unicode.generator} \
        --input=${unicode.ucd}/ \
        --output="$TMPDIR/generated" \
        --core-prop=Uppercase \
        --core-prop=Lowercase
      diff --unified ${sources.primSrc pkgs}/src/GHC/Prim/Unicode.hs "$generated"
      touch "$out"
    '';

  nixLint = mkSourceCheck "aihc-nix-lint" (sources.nixSrc pkgs) [pkgs.statix] ''
    statix check flake.nix
  '';

  nixFormat = mkSourceCheck "aihc-nix-format" (sources.nixSrc pkgs) [pkgs.alejandra] ''
    alejandra --check .
  '';

  cLint = mkSourceCheck "aihc-c-lint" (sources.cSrc pkgs) [pkgs.clang-tools pkgs.findutils] ''
    while IFS= read -r -d "" file; do
      if [[ "$file" == *core-libs/aihc-rts/wasm/*.c || "$file" == *aihc_host_wasip3.c ]]; then
        clang-tidy-unwrapped --quiet "$file" -- \
          --target=wasm32-wasip3 \
          --sysroot=${wasmSysroot} \
          -std=c11 -Wall -Wextra -Wpedantic \
          -Icore-libs/aihc-rts/wasm \
          -Icore-libs/aihc-rts/native \
          -isystem core-libs/aihc-rts/wasm/generated
      else
        clang-tidy --quiet "$file" -- ${pkgs.lib.escapeShellArgs cTidyCompilerFlags}
      fi
    done < <(find . -type f -name '*.c' -not -path '*/generated/*' -print0)
  '';

  cFormat = mkSourceCheck "aihc-c-format" (sources.cSrc pkgs) [pkgs.clang-tools pkgs.findutils] ''
    find . -type f \( -name '*.c' -o -name '*.h' \) -not -path '*/generated/*' -print0 \
      | xargs -0 -r clang-format --dry-run --Werror
  '';

  # The WASI 0.3 C bindings of aihc-rts are committed, so a compiler needs no
  # wit-bindgen to build a wasm32-wasip3 program. This keeps them what the
  # pinned wit-bindgen writes from the world; scripts/update-wit-bindings.sh
  # rewrites them.
  witBindings =
    pkgs.runCommand "aihc-wit-bindings" {
      nativeBuildInputs = [pkgs.diffutils pkgs.wit-bindgen pkgs.python3];
    } ''
      mkdir -p scripts bin/aihc/compiler/wasm/runtime core-libs/aihc-rts
      cp ${../update-wit-bindings.sh} scripts/update-wit-bindings.sh
      ln -s ${sources.aihcSrc pkgs}/bin/aihc/compiler/wasm/runtime/wit bin/aihc/compiler/wasm/runtime/wit
      ln -s ${sources.rtsSrc pkgs}/wasm core-libs/aihc-rts/wasm
      bash scripts/update-wit-bindings.sh --check
      touch "$out"
    '';

  cabalFormat = mkSourceCheck "aihc-cabal-format" (sources.cabalSrc pkgs) [pkgs.haskellPackages.cabal-gild pkgs.findutils] ''
    failed=0
    while IFS= read -r -d "" file; do
      cabal-gild --mode check --input "$file" || failed=1
    done < <(find . -type f -name '*.cabal' -print0)
    test "$failed" -eq 0
  '';

  # The other core libraries, installed on top of the toolchain of the host
  # backend. The toolchain derivation already installs aihc-prim and
  # aihc-base with --lint, so this check does not compile them again.
  coreLibrariesInstall =
    pkgs.runCommand "aihc-core-libraries-install" {
      src = coreLibrariesSource;
      nativeBuildInputs = coreLibraryInstallInputs ++ [pkgs.findutils];
    } ''
      cd "$src"
      ${coreLibraryInstallSetup}
      store="$TMPDIR/store"
      cp -R --no-preserve=mode ${exampleToolchainFor hostBackendTarget} "$store"

      # aihc-template-haskell depends on base, so this install reuses the
      # aihc-base of the toolchain.
      ${aihcExe} install core-libs/aihc-template-haskell --store "$store" --immutable --keep-core --lint --target ${hostBackendTarget}

      test -n "$(find "$store" -path '*/Language/Haskell/TH/core.fc' -print -quit)"
      test -n "$(find "$store" -path '*/GHC/Internal/TH/Syntax/GHC.Internal.TH.Syntax.o' -print -quit)"
      archive="$(find "$store" -path '*/lib/libaihc-template-haskell.a' -print -quit)"
      test -n "$archive"
      test -s "$archive"
      test -z "$(find "$store" -type f -name 'core.bad' -print -quit)"

      # aihc-heap depends on base only, so the install reuses aihc-base.
      ${aihcExe} install core-libs/aihc-heap --store "$store" --immutable --keep-core --lint --target ${hostBackendTarget}

      test -n "$(find "$store" -path '*/GHC/Exts/Heap/core.fc' -print -quit)"
      heap_archive="$(find "$store" -path '*/lib/libaihc-heap.a' -print -quit)"
      test -n "$heap_archive"
      test -s "$heap_archive"
      test -z "$(find "$store" -type f -name 'core.bad' -print -quit)"
      touch "$out"
    '';

  # Everything a derivation needs to run the compiler against a store: the
  # tools the backends call, and the environment of the wasm32-wasip3 target.
  coreLibraryInstallInputs = [
    pkgs.llvmPackages.bintools
    pkgs.llvmPackages.clang
    pkgs.llvmPackages.clang-unwrapped
    pkgs.wasm-tools
    pkgs.wasm-component-ld
    wasmLd
  ];
  coreLibraryInstallSetup = ''
    export GHCRTS="-N4 -A64m"
    export LANG=C.UTF-8
    export LC_ALL=C.UTF-8
    export AIHC_WASM_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
    export AIHC_WASM_SYSROOT=${wasmSysroot}
  '';

  # aihc-prim on its own, one derivation per target. The example toolchains
  # layer aihc-base on these, so aihc-prim,
  # and the runtime it depends on, compile once per target rather than once
  # per consumer. The lint that the toolchain used to run over aihc-prim while
  # installing aihc-base runs here instead: a store that already holds
  # aihc-prim does not compile it again.
  primStoreWith = extraSetup: target:
    pkgs.runCommand "aihc-prim-store-${target}" {
      src = coreLibrariesSource;
      nativeBuildInputs = coreLibraryInstallInputs;
    } ''
      cd "$src"
      ${coreLibraryInstallSetup}
      ${extraSetup}
      mkdir -p "$out"

      ${aihcExe} install core-libs/aihc-prim --store "$out" --immutable --lint --target ${target}

      test -n "$(find "$out" -type f -name 'libaihc-prim.a' -print -quit)"
      test -n "$(find "$out" -type f -name 'libaihc-rts.a' -print -quit)"
    '';

  # The compiler owns preparation of the installed toolchain: ordinary package
  # installation emits the reusable library interfaces and target-specific
  # archives, and the runtime is the aihc-rts package that aihc-prim depends
  # on.
  #
  # One derivation per target, rather than one that loops over them: installing
  # aihc-base takes minutes and runs single-threaded, so a combined derivation
  # serialised work that has no dependency between targets. Everything a target
  # writes is under a path named after it, so the outputs never overlap.
  exampleToolchainFor = exampleToolchainWith "";

  # The macOS SDK headers, fetched the way nixpkgs fetches them for its own
  # Darwin toolchain: a fixed-output download of Apple's Command Line Tools
  # package, so it builds on any host and comes from the public cache. With
  # it, a Linux host compiles the C runtime and package C sources for
  # apple-arm64. The unwrapped Clang is used because the nixpkgs wrapper
  # injects Linux arguments that Clang rejects for a Darwin target.
  appleSdkVersions = builtins.fromJSON (builtins.readFile "${pkgs.path}/pkgs/by-name/ap/apple-sdk/metadata/versions.json");
  appleSdk = pkgs.callPackage "${pkgs.path}/pkgs/by-name/ap/apple-sdk/common/fetch-sdk.nix" {} appleSdkVersions."15";
  crossSetupFor = target:
    if target == "apple-arm64"
    then ''
      export AIHC_APPLE_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
      export AIHC_APPLE_SDK=${appleSdk}
    ''
    else "";

  exampleToolchainWith = extraSetup: target:
    pkgs.runCommand "aihc-example-toolchain-${target}" {
      src = coreLibrariesSource;
      nativeBuildInputs = coreLibraryInstallInputs ++ [pkgs.wit-bindgen];
    } ''
      cd "$src"
      # Core library modules can use four compiler workers.
      # Package checks also use four compiler workers.
      # Example checks use two compiler workers each.
      # The compiler wrapper limits each process to a 2 GB heap.
      ${coreLibraryInstallSetup}
      ${extraSetup}
      mkdir -p "$out"

      # aihc-prim and the runtime come from the per-target store, so this
      # install compiles aihc-base alone.
      cp -R --no-preserve=mode ${primStoreWith extraSetup target}/. "$out/"
      ${aihcExe} install core-libs/aihc-base --store "$out" --immutable --lint --target ${target}

      test -n "$(find "$out" -type f -name 'package.cbor' -print -quit)"
      test -n "$(find "$out" -type f -name 'libaihc-base.a' -print -quit)"
      test -n "$(find "$out" -type f -name 'libaihc-rts.a' -print -quit)"
    '';

  hackage = import ./hackage-packages.nix;
  hackageInstallTargets = ["llvm"] ++ pkgs.lib.optional (nativeBackend != null) nativeBackend;
  exampleExtraHackagePackages = {
    bytestring = ["deepseq" "bytestring"];
    containers = ["deepseq" "array" "containers"];
    pretty = ["deepseq" "pretty"];
    text = ["deepseq" "array" "containers" "bytestring" "binary" "text"];
  };
  findHackagePackage = name:
    pkgs.lib.findFirst (package: package.name == name) (throw "missing Hackage package ${name}") hackage.packages;

  # Every package an example may ask for, across all examples.
  exampleExtraPackageNames =
    pkgs.lib.unique (builtins.concatLists (builtins.attrValues exampleExtraHackagePackages));

  # The packages installed for a target: those whose own target list names it,
  # plus the extras the examples for that target need. A target that only
  # appears in examples, such as wasm32-wasip3, installs the extras alone.
  hackagePackagesFor = target:
    builtins.filter (
      package:
        builtins.elem target (package.targets or hackageInstallTargets)
        || builtins.elem package.name exampleExtraPackageNames
    )
    hackage.packages;

  # Retain one package store per target. Dependent checks reuse this output.
  # `extraSetup` carries the environment a cross target needs, and must match
  # the toolchain the store is layered on, so the cross bundles reuse these
  # stores instead of installing the same packages again.
  hackageStoreWith = extraSetup: target: package: let
    src = hackage.fetchPackage pkgs package;
    dependencies = package.dependencies or [];
    # Reuse registered dependencies with the same source and version.
    reusableDependencies = builtins.filter (entry:
      builtins.any (dependency:
        entry.name
        == dependency.name
        && entry.version == dependency.version
        && entry.hash == dependency.hash)
      dependencies)
    hackage.packages;
    lintFlag = pkgs.lib.optionalString (package.lint or true) "--lint";
    linkWorkspaceEntry = entry: ''
      ln -sfn ${hackage.fetchPackage pkgs entry} "$workspace/${entry.name}"
    '';
  in
    pkgs.runCommand "aihc-hackage-install-${package.name}-${package.version}-${target}" {
      nativeBuildInputs = [
        pkgs.findutils
        pkgs.llvmPackages.bintools
        pkgs.llvmPackages.clang
        pkgs.llvmPackages.clang-unwrapped
        pkgs.wasm-tools
        pkgs.wasm-component-ld
        wasmLd
        pkgs.haskellPackages.hsc2hs
        pkgs.haskellPackages.happy
        pkgs.haskellPackages.alex
        pkgs.haskellPackages.c2hs
      ];
    } ''
      set -euo pipefail
      export GHCRTS="-N4 -A64m"
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      export AIHC_WASM_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
      export AIHC_WASM_SYSROOT=${wasmSysroot}
      ${extraSetup}
      coreLibsRoot="$TMPDIR/aihc-core-libs-root"
      mkdir -p "$coreLibsRoot"
      ln -sfn ${coreLibrariesSource}/core-libs "$coreLibsRoot/core-libs"
      export AIHC_CORE_LIBS_ROOT="$coreLibsRoot"
      cp -R --no-preserve=mode ${exampleToolchainWith extraSetup target} "$out"
      # Every dependency store is itself layered on this same toolchain
      # derivation, so most of what follows is already present byte for byte.
      # -n skips those rather than rewriting them; the paths that do differ are
      # named after a content fingerprint, so equal names mean equal content.
      ${pkgs.lib.concatMapStringsSep "\n" (dependency: ''
          cp -Rn --no-preserve=mode ${hackageStoreWith extraSetup target dependency}/. "$out/"
        '')
        reusableDependencies}
      workspace="$TMPDIR/workspace"
      mkdir -p "$workspace"
      ln -sfn ${src} "$workspace/${package.name}"
      ${pkgs.lib.concatMapStrings linkWorkspaceEntry dependencies}

      install_output=$(${aihcExe} install "$workspace/${package.name}" --store "$out" --immutable ${lintFlag} --target ${target})
      printf '%s\n' "$install_output"
      test -s "''${install_output#store: }/lib/lib${package.name}.a"
      test -z "$(find "$out" -type f -name 'core.bad' -print -quit)"
    '';

  hackageStoreFor = hackageStoreWith "";

  # One store per target holding every package that target installs. Each
  # package is still its own derivation, so they build in parallel; this only
  # gathers them. Examples and the cross bundles point at this instead of
  # copying an overlapping subset per example, or reinstalling from source.
  hackageStoreAllWith = extraSetup: target: let
    packages = hackagePackagesFor target;
  in
    if packages == []
    then exampleToolchainWith extraSetup target
    else
      pkgs.runCommand "aihc-hackage-store-${target}" {} ''
        mkdir -p "$out"
        ${pkgs.lib.concatMapStringsSep "\n" (package: ''
            cp -Rn --no-preserve=mode ${hackageStoreWith extraSetup target package}/. "$out/"
          '')
          packages}
      '';

  hackageStoreAllFor = hackageStoreAllWith "";

  hackageInstallCases = pkgs.lib.concatMap (package:
    map (target: {
      name = "${package.name}-${package.version}-${target}";
      path = hackageStoreFor target package;
    }) (package.targets or hackageInstallTargets))
  hackage.packages;

  # Each package and target has an independent installation check.
  hackageInstallTests = assert hackage.packages != [];
    pkgs.linkFarm "aihc-hackage-install-tests" hackageInstallCases;

  # The install matrix and the examples that use its packages. The daily
  # Hackage workflow builds this; the PR gate does not, because the chain
  # deepseq, bytestring, text was the last derivation of every run.
  hackageChecks = pkgs.linkFarm "aihc-hackage-checks" (
    [
      {
        name = "install";
        path = hackageInstallTests;
      }
    ]
    ++ pkgs.lib.concatMap (exampleName:
      map (target: {
        name = "example-${exampleName}-${target}";
        path = mkExampleTest exampleName target;
      })
      backends
      ++ [
        {
          name = "wasip3-example-${exampleName}";
          path = mkWasip3ExampleTest exampleName;
        }
      ])
    hackageExampleNames
  );

  # An example with no extra packages waits only for the toolchain, so it still
  # points at that rather than at the shared package store: making every example
  # wait for every package would put the whole install matrix on their path.
  exampleStoreFor = target: exampleName: let
    extraNames = exampleExtraHackagePackages.${exampleName} or [];
  in
    if extraNames == []
    then exampleToolchainFor target
    else hackageStoreAllFor target;

  # build computes the store directory of each package from its plan, which
  # reads the Cabal files of the package and its dependencies. The extra
  # packages of an example therefore come with their sources in a workspace.
  exampleWorkspaceFor = exampleName: let
    extraNames = exampleExtraHackagePackages.${exampleName} or [];
  in
    pkgs.linkFarm "aihc-example-workspace-${exampleName}" (map (name: let
        package = findHackagePackage name;
      in {
        inherit name;
        path = hackage.fetchPackage pkgs package;
      })
      extraNames);

  examplePackageFlags = exampleName: let
    extraNames = exampleExtraHackagePackages.${exampleName} or [];
  in
    pkgs.lib.concatMapStringsSep " " (name: "--package ${pkgs.lib.escapeShellArg name}") extraNames
    + pkgs.lib.optionalString (extraNames != []) " --workspace ${exampleWorkspaceFor exampleName}";

  # The plan of an executable names the core libraries, so build needs
  # their Cabal files even when the store already holds them.
  exportCoreLibsRoot = ''
    coreLibsRoot="$TMPDIR/aihc-core-libs-root"
    mkdir -p "$coreLibsRoot"
    ln -sfn ${coreLibrariesSource}/core-libs "$coreLibsRoot/core-libs"
    export AIHC_CORE_LIBS_ROOT="$coreLibsRoot"
  '';

  exampleTestInputs = [
    pkgs.coreutils
    pkgs.diffutils
    pkgs.findutils
    pkgs.llvmPackages.bintools
    pkgs.llvmPackages.clang
  ];

  mkExampleTest = exampleName: target:
    mkSourceCheck "aihc-example-${exampleName}-${target}" (exampleSources.${exampleName}) exampleTestInputs ''
      set -euo pipefail
      export GHCRTS="-N2 -A16m"
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      ${exportCoreLibsRoot}
      empty_stderr="$TMPDIR/empty-stderr"
      touch "$empty_stderr"
      package_flags=(${examplePackageFlags exampleName})

      source="examples/${exampleName}/Main.hs"
      example_directory=$(dirname "$source")
      example_name=${pkgs.lib.escapeShellArg exampleName}
      # These allocation tests need more time when other checks use the CPU.
      run_timeout=${
        if builtins.elem exampleName ["gc-stack-growth" "safe-foreign-calls"]
        then "30s"
        else "10s"
      }
      expected_stdout="$example_directory/stdout"
      if [[ ! -f "$expected_stdout" ]]; then
        echo "Missing expected stdout for $source: $expected_stdout" >&2
        exit 1
      fi

      store=${exampleStoreFor target exampleName}
      ${pkgs.lib.concatMapStringsSep "\n" renderExampleTest (builtins.filter (entry: entry.backend == target) compilationMatrix)}
      touch "$out"
    '';

  exampleCases = pkgs.lib.concatMap (exampleName:
    map (target: {
      name = "${exampleName}-${target}";
      path = mkExampleTest exampleName target;
    })
    backends)
  coreExampleNames;

  mkGhcExampleTest = exampleName:
    mkSourceCheck "aihc-ghc-example-${exampleName}" (exampleSources.${exampleName}) [pkgs.coreutils pkgs.diffutils (projectHsPackages pkgs).ghc] ''
      set -euo pipefail
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      empty_stderr="$TMPDIR/empty-stderr"
      touch "$empty_stderr"

      source="examples/${exampleName}/Main.hs"
      example_directory=$(dirname "$source")
      example_name=${pkgs.lib.escapeShellArg exampleName}
      expected_stdout="$example_directory/stdout"
      if [[ ! -f "$expected_stdout" ]]; then
        echo "Missing expected stdout for $source: $expected_stdout" >&2
        exit 1
      fi

      stdin_file=/dev/null
      if [[ -f "$example_directory/stdin" ]]; then
        stdin_file="$example_directory/stdin"
      fi
      example_args=()
      if [[ -f "$example_directory/args" ]]; then
        mapfile -t example_args < "$example_directory/args"
      fi
      expected_stderr="$empty_stderr"
      if [[ -f "$example_directory/stderr" ]]; then
        expected_stderr="$example_directory/stderr"
      fi
      expected_exit=0
      if [[ -f "$example_directory/exit" ]]; then
        expected_exit=$(<"$example_directory/exit")
      fi
      if [[ -f "$example_directory/exit.ghc" ]]; then
        expected_exit=$(<"$example_directory/exit.ghc")
      fi

      actual_stdout="$TMPDIR/$example_name.stdout"
      actual_stderr="$TMPDIR/$example_name.stderr"
      executable="$TMPDIR/$example_name-ghc"
      ghc_output_directory="$TMPDIR/$example_name-ghc-build"
      run_directory="$TMPDIR/$example_name.run"
      mkdir -p "$ghc_output_directory" "$run_directory"
      # An example can give GHC more flags, for example -threaded for a safe
      # foreign call that blocks.
      ghc_flags=()
      if [[ -f "$example_directory/ghc-flags" ]]; then
        mapfile -t ghc_flags < "$example_directory/ghc-flags"
      fi
      if timeout --foreground --kill-after=5s 120s \
        ghc -v0 -package-env - "''${ghc_flags[@]}" -outputdir "$ghc_output_directory" "$source" -o "$executable"; then
        :
      else
        compile_exit=$?
        echo "GHC failed to compile $example_name with exit $compile_exit" >&2
        exit "$compile_exit"
      fi
      if timeout --foreground --kill-after=5s 120s \
        bash -c 'run_directory=$1; executable=$2; argv0=$3; shift 3; cd "$run_directory"; exec -a "$argv0" "$executable" "$@"' \
        bash "$run_directory" "$executable" "$example_name" "''${example_args[@]}" \
        < "$stdin_file" > "$actual_stdout" 2> "$actual_stderr"; then
        actual_exit=0
      else
        actual_exit=$?
      fi

      if [[ "$actual_exit" -eq 124 || "$actual_exit" -eq 137 ]]; then
        echo "Timed out running $example_name with GHC" >&2
        cat "$actual_stderr" >&2
        exit 1
      fi
      if [[ "$expected_exit" == nonzero ]]; then
        if [[ "$actual_exit" -eq 0 ]]; then
          echo "Expected $example_name/GHC to fail" >&2
          exit 1
        fi
      elif [[ "$expected_exit" =~ ^[0-9]+$ ]]; then
        if [[ "$actual_exit" -ne "$expected_exit" ]]; then
          echo "Expected $example_name/GHC to exit with $expected_exit, got $actual_exit" >&2
          cat "$actual_stderr" >&2
          exit 1
        fi
      else
        echo "Invalid expected exit status for $example_name: $expected_exit" >&2
        exit 1
      fi

      diff --unified \
        --label "$example_name/stdout-expected" \
        --label "$example_name/stdout-ghc" \
        "$expected_stdout" "$actual_stdout"
      # GHC's uncaught-exception diagnostics vary by version and platform.
      # For expected failures, stdout and the nonzero status are the stable contract.
      if [[ "$expected_exit" != nonzero ]]; then
        diff --unified \
          --label "$example_name/stderr-expected" \
          --label "$example_name/stderr-ghc" \
          "$expected_stderr" "$actual_stderr"
      fi
      touch "$out"
    '';

  ghcExampleCases =
    map (exampleName: {
      name = exampleName;
      path = mkGhcExampleTest exampleName;
    })
    exampleNames;

  ghcExampleTest = assert exampleNames != [];
    pkgs.linkFarm "aihc-ghc-example-test" ghcExampleCases;

  # The manual shows the intermediate programs of its pipeline examples.
  # `aihc-dev pipeline-examples` compiles them in memory with the compiler
  # libraries of this commit, so the manual always agrees with the compiler.
  # A compiler change that cannot compile an example breaks this derivation
  # and thus the manual build.
  # The released aihc builds aihc-dev, as in the aihc-tests job of CI.
  pipelineExamplesAihcDev = pkgs.lib.getExe' aihcCompiler.aihc-dev "aihc-dev";
  pipelineExamples = pkgs.runCommand "aihc-manual-pipeline-examples" {} ''
    export LANG=C.UTF-8
    export LC_ALL=C.UTF-8
    export AIHC_PRIM_SRC=${sources.primSrc pkgs}
    ${pipelineExamplesAihcDev} pipeline-examples \
      ${../../docs/aihc-manual/pipeline-examples} \
      --output "$out"
  '';

  editorGrammars = mkEditorGrammars pkgs;

  manual = mkManual pkgs pipelineExamples editorGrammars;

  # Every example uses LLVM and the available host-native backend. Nix
  # schedules independent examples in parallel against the immutable shared
  # library and runtime artifacts.
  examplesTests = assert coreExampleNames != [];
    pkgs.linkFarm "aihc-examples-tests" exampleCases;

  wasip3ExampleInputs = [
    pkgs.coreutils
    pkgs.diffutils
    pkgs.findutils
    pkgs.llvmPackages.bintools
    pkgs.llvmPackages.clang-unwrapped
    pkgs.wasm-tools
    pkgs.wasm-component-ld
    pkgs.wasmtime
    wasmLd
  ];

  mkWasip3ExampleTest = exampleName:
    mkSourceCheck "aihc-wasip3-example-${exampleName}" (exampleSources.${exampleName}) wasip3ExampleInputs ''
      set -euo pipefail
      export GHCRTS="-N2 -A16m"
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      export AIHC_WASM_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
      export AIHC_WASM_SYSROOT=${wasmSysroot}
      ${exportCoreLibsRoot}
      empty_stderr="$TMPDIR/empty-stderr"
      touch "$empty_stderr"
      package_flags=(${examplePackageFlags exampleName})

      source="examples/${exampleName}/Main.hs"
      example_directory=$(dirname "$source")
      example_name=${pkgs.lib.escapeShellArg exampleName}
      expected_stdout="$example_directory/stdout"
      if [[ ! -f "$expected_stdout" ]]; then
        echo "Missing expected stdout for $source: $expected_stdout" >&2
        exit 1
      fi

      store=${exampleStoreFor "wasm32-wasip3" exampleName}
      ${pkgs.lib.concatMapStringsSep "\n" renderWasip3ExampleTest (wasip3CompilationModes exampleName)}

      touch "$out"
    '';

  wasip3ExampleCases =
    map (exampleName: {
      name = exampleName;
      path = mkWasip3ExampleTest exampleName;
    })
    wasip3CoreExampleNames;

  # Every example gets one incremental WASI smoke test. Nix schedules these
  # derivations in parallel against the immutable shared library and runtime
  # artifacts. Whole-program linking has focused CLI coverage because it
  # intentionally recompiles the merged dependency bodies.
  wasip3ExampleTest = assert wasip3CoreExampleNames != [];
    pkgs.linkFarm "aihc-wasip3-example-test" wasip3ExampleCases;
  # Compile every example for one target without linking. Each example gets a
  # relocatable bundle that `aihc link-exe`, or the C driver for the target,
  # turns into the executable on a host that has the linker but not the
  # compiler. The weekly cross-compilation workflow builds this on Linux and
  # links the bundles on macOS. A failing example records its status and log
  # instead of failing the derivation, so the consumer reports every example.
  crossExampleBundlesFor = target: let
    crossSetup = crossSetupFor target;
    toolchain = exampleToolchainWith crossSetup target;
    # The extras come from the shared package store for the target, built with
    # the same cross setup as the toolchain it is layered on. Each example used
    # to reinstall its extras from source into a private copy, so a package an
    # example needs was compiled once here and again for every other example
    # that named it.
    packageStore = hackageStoreAllWith crossSetup target;
    storeFor = exampleName:
      if (exampleExtraHackagePackages.${exampleName} or []) == []
      then toolchain
      else packageStore;
    renderExample = exampleName: ''
      example_name=${pkgs.lib.escapeShellArg exampleName}
      bundle="$out/$example_name"
      mkdir -p "$bundle"
      cp -R --no-preserve=mode "examples/$example_name" "$bundle/example"
      if (
        set -euo pipefail
        ${exportCoreLibsRoot}
        package_flags=(${examplePackageFlags exampleName})
        store=${storeFor exampleName}
        timeout --foreground --kill-after=5s 300s ${aihcExe} build "examples/$example_name/Main.hs" \
          --target ${target} \
          --store "$store" \
          --build-root "$TMPDIR/.aihc-target-$example_name" \
          "''${package_flags[@]}" \
          --no-link \
          --output "$bundle/link"
      ) > "$bundle/compile.log" 2>&1; then
        echo ok > "$bundle/status"
      else
        echo compile-failed > "$bundle/status"
        echo "Compiler failed for $example_name/${target}" >&2
      fi
    '';
  in
    pkgs.runCommand "aihc-cross-examples-${target}" {
      src = examplesSource;
      nativeBuildInputs = exampleTestInputs;
    } ''
      cd "$src"
      export GHCRTS="-N2 -A16m"
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      ${crossSetupFor target}
      mkdir -p "$out"
      echo ${target} > "$out/target"
      ${pkgs.lib.concatMapStrings renderExample exampleNames}
      # Every bundle carries its own copy of the library, entry, and runtime
      # archives. Hard-link identical inputs so an archive of the output
      # stays close to the size of one bundle.
      declare -A seen=()
      while IFS= read -r -d "" input; do
        digest=$(sha256sum "$input" | cut -d ' ' -f 1)
        if [[ -n "''${seen[$digest]:-}" ]]; then
          ln -f "''${seen[$digest]}" "$input"
        else
          seen[$digest]="$input"
        fi
      done < <(find "$out" -path '*/link/inputs/*' -type f -print0 | sort -z)
    '';
  # The test suites of the project packages, built by the released aihc and
  # not by GHC. See aihc-test-suites.nix. The set is empty on a system
  # without a release.
  aihcTestSuites = import ./aihc-test-suites.nix {
    inherit pkgs;
    aihc = mkAihcRelease pkgs;
    planSource = sources.projectPlanSrc pkgs;
    testSource = directories: sources.projectTestSrc directories pkgs;
  };
in {
  # GHC does not build aihc in Nix. The aihc-tests job of the CI workflow
  # builds aihc incrementally with the released aihc, and it does the work
  # of core-libraries-install and manual. See scripts/ci-aihc-tests.sh.
  # These derivations stay packages. They do not exist on a system without
  # a release of aihc.
  checks =
    {
      vscode-lir = mkLirExtension pkgs;
      aihc-grammars = editorGrammars;
      unicode-generated = unicodeGenerated;
      nix-lint = nixLint;
      nix-format = nixFormat;
      c-lint = cLint;
      c-format = cFormat;
      wit-bindings = witBindings;
      cabal-format = cabalFormat;
    }
    // pkgs.lib.optionalAttrs (aihcTestSuites ? aihc-test-suites) {
      inherit (aihcTestSuites) aihc-test-suites aihc-haddock;
    };
  packages =
    pkgs.lib.optionalAttrs (aihcCompiler != null) {
      inherit manual pipelineExamples;
      core-libraries-install = coreLibrariesInstall;
      hackage-checks = hackageChecks;
      examples-tests = examplesTests;
      wasip3-example-test = wasip3ExampleTest;
      docs = manual;
      default = manual;
      cross-examples-apple-arm64 = crossExampleBundlesFor "apple-arm64";
    }
    // aihcTestSuites;
}
