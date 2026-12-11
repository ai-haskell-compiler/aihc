# The aihc and aihc-dev executables and the report tools of this repository,
# built by the pinned release of aihc (aihc-release.nix). GHC does not build
# them.
#
# Each executable builds with the plan of the aihc.lock of its package. One
# derivation builds the core and Hackage packages of a lock. One aihc
# process builds them in parallel. One derivation for each package is much
# slower, because each aihc process uses all processors. A second
# derivation builds the local packages. Thus a change to the Haskell sources
# of the repository builds only the local packages of the lock.
#
# The value is null on a system without a release. Otherwise, it has one
# attribute for each executable: aihc, aihc-dev, resolve-extension-progress,
# and fixture-extension-progress.
{
  pkgs,
  # The released aihc that builds the executables, or null.
  aihc,
  # The WASI sysroot of Template Haskell splices.
  wasmSysroot,
  # cabal.project, the cabal files, and the aihc.lock files.
  planSource,
  # A function that selects the sources of some package directories.
  packageSource,
}: let
  lockPackages = import ./aihc-lock.nix {
    inherit pkgs aihc;
    # The C libraries that the packages of the plans link: libffi for
    # the aihc tests, zlib for zlib, and curses for terminfo.
    systemLibraries = [pkgs.libffi pkgs.zlib pkgs.ncurses];
    # The compiler runs the tests and the Hackage builds. At -O0, the
    # compiler is 10 to 20 times slower than at -O1.
    buildFlags = ["-O1"];
    # -Wall -Werror makes each warning of the local packages an error.
    # aihc 0.3.6 gives false unused-binds warnings for a function with more
    # than one equation, and a missing-signatures warning for the generated
    # entry module. Remove the three -Wno options when the release has the
    # corrections.
    localBuildFlags = ["-Wall" "-Werror" "-Wno-unused-top-binds" "-Wno-unused-local-binds" "-Wno-missing-signatures"];
    # aihc-dev embeds files with Template Haskell. The splices run as
    # wasm32-wasip3 code.
    extraInputs = [
      pkgs.llvmPackages.clang-unwrapped
      pkgs.wasm-tools
      pkgs.wasm-component-ld
      (pkgs.writeShellScriptBin "wasm-ld" ''
        exec ${pkgs.lld}/bin/wasm-ld "$@"
      '')
    ];
    extraEnvironment = ''
      export AIHC_WASM_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
      export AIHC_WASM_SYSROOT=${wasmSysroot}
    '';
  };

  # The directory of a project package.
  directoryOf = name: let
    found = builtins.filter (candidate: builtins.pathExists "${planSource}/${candidate}/${name}.cabal") (
      map (prefix: "${prefix}/${name}") ["bin" "components" "tooling" "core-libs"]
    );
  in
    if found == []
    then throw "aihc-compiler: no project package ${name}"
    else builtins.head found;

  # Build one executable of the package in the directory, with the plan of
  # its lock. The sources are the local packages of the lock and the extra
  # directories.
  buildExecutable = {
    directory,
    executable,
    extraDirectories ? [],
  }: let
    lockFile = "${planSource}/${directory}/aihc.lock";
    lock = builtins.fromTOML (builtins.readFile lockFile);
    localEntries = builtins.filter (entry: entry.source == "local") lock.platforms.${lockPackages.platform.lockPlatform};
    localDirectories = map (entry: directoryOf entry.name) localEntries;
  in
    lockPackages.buildPackage {
      name = executable;
      src = packageSource (pkgs.lib.unique ([directory] ++ localDirectories ++ extraDirectories));
      input = baseNameOf directory;
      inherit lockFile;
      executables = [executable];
      oneDependencyBuild = true;
    };

  # The data files of the aihc package. They are the WIT world of the
  # wasm32-wasip3 link and the runtime of the wasm engine.
  dataDirectory = "compiler/wasm/runtime";
  dataSource = packageSource ["bin/aihc/${dataDirectory}"];

  # The released aihc writes a Paths_aihc with the data directory under
  # /usr/local. That directory does not exist in the Nix sandbox. Thus put
  # the data files in "$out/share/aihc" and wrap the executable. The wrapper
  # gives that directory in aihc_datadir.
  withDataFiles = executable: package:
    pkgs.runCommand "${executable}-with-data-files" {
      nativeBuildInputs = [pkgs.makeWrapper];
      meta.mainProgram = executable;
    } ''
      mkdir -p "$out/share/aihc/${dataDirectory}"
      cp -R --no-preserve=mode ${dataSource}/bin/aihc/${dataDirectory}/. "$out/share/aihc/${dataDirectory}/"
      test -f "$out/share/aihc/${dataDirectory}/wit/command.wit"
      makeWrapper ${package}/bin/${executable} "$out/bin/${executable}" \
        --set aihc_datadir "$out/share/aihc"
    '';
in
  if aihc == null
  then null
  else {
    aihc = withDataFiles "aihc" (buildExecutable {
      directory = "bin/aihc";
      executable = "aihc";
    });
    # aihc-dev links the aihc library, which reads the same data files.
    aihc-dev = withDataFiles "aihc-dev" (buildExecutable {
      directory = "bin/aihc-dev";
      executable = "aihc-dev";
      # `aihc-dev explore` embeds the TextMate grammars.
      extraDirectories = ["editors/grammars/syntaxes"];
    });
    # The report tools of scripts/update-generated-content.sh.
    resolve-extension-progress = buildExecutable {
      directory = "tooling/aihc-resolve-tooling-common";
      executable = "resolve-extension-progress";
    };
    fixture-extension-progress = buildExecutable {
      directory = "tooling/aihc-testing";
      executable = "fixture-extension-progress";
    };
  }
