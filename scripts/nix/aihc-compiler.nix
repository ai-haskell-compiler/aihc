# The aihc and aihc-dev executables of this repository, built by the pinned
# release of aihc (aihc-release.nix). GHC does not build them.
#
# One derivation builds the core and Hackage packages of bin/aihc/aihc.lock.
# One aihc process builds them in parallel. One derivation for each package
# is much slower, because each aihc process uses all processors. A second
# derivation builds the local packages. Thus a change to the Haskell sources
# of the repository builds only the local packages of the lock.
#
# The value is null on a system without a release.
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
    # The C libraries that the packages of the plan link: libffi for
    # aihc-testing, zlib for zlib, and curses for terminfo.
    systemLibraries = [pkgs.libffi pkgs.zlib pkgs.ncurses];
    # The compiler runs the tests and the Hackage builds. At -O0, the
    # compiler is 10 to 20 times slower than at -O1.
    buildFlags = ["-O1"];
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

  directory = "bin/aihc";
  lockFile = "${planSource}/${directory}/aihc.lock";

  # The directories of the local packages of the lock.
  localDirectories = let
    lock = builtins.fromTOML (builtins.readFile lockFile);
    entries = builtins.filter (entry: entry.source == "local") lock.platforms.${lockPackages.platform.lockPlatform};
    directoryOf = name: let
      found = builtins.filter (candidate: builtins.pathExists "${planSource}/${candidate}/${name}.cabal") (
        map (prefix: "${prefix}/${name}") ["bin" "components" "tooling" "core-libs"]
      );
    in
      if found == []
      then throw "aihc-compiler: no project package ${name}"
      else builtins.head found;
  in
    map (entry: directoryOf entry.name) entries;
in
  if aihc == null
  then null
  else
    lockPackages.buildPackage {
      name = "aihc";
      src = packageSource (pkgs.lib.unique ([directory] ++ localDirectories ++ [
        # aihc-dev embeds the TextMate grammars.
        "editors/grammars/syntaxes"
      ]));
      input = "aihc";
      inherit lockFile;
      executables = ["aihc" "aihc-dev"];
      oneDependencyBuild = true;
    }
