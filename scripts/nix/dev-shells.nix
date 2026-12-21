{
  mkWasiSysroot,
  mkEditorGrammars,
  mkAihcRelease,
}: pkgs: let
  wasmEnvironment = {
    AIHC_WASM_CLANG = "${pkgs.llvmPackages.clang-unwrapped}/bin/clang";
    AIHC_WASM_SYSROOT = mkWasiSysroot pkgs;
  };
  # The C libraries that the packages of the aihc plans link.
  ciLibraries = [pkgs.libffi pkgs.zlib pkgs.ncurses];
  # The released aihc. It is null on a system with no release.
  aihcRelease = mkAihcRelease pkgs;
  # The tools of each shell. The released aihc builds and tests the
  # project, so no shell has GHC or Cabal.
  tools =
    [
      pkgs.alejandra
      # scripts/repository-files.sh lists the files of the repository with git.
      pkgs.git
      pkgs.clang-tools
      (pkgs.writeShellScriptBin "wasm-ld" ''
        exec ${pkgs.lld}/bin/wasm-ld "$@"
      '')
      pkgs.wasm-tools
      pkgs.wasm-component-ld
      pkgs.wasmtime
      pkgs.nodejs_24
      pkgs.haskellPackages.hsc2hs
      pkgs.haskellPackages.happy
      pkgs.haskellPackages.alex
      pkgs.haskellPackages.c2hs
      pkgs.wit-bindgen
      # The aihc tests bind to libffi.
      pkgs.libffi
      pkgs.zlib
      # terminfo links curses.
      pkgs.ncurses
      pkgs.lz4
      pkgs.python3Packages.mkdocs-material
      (mkEditorGrammars pkgs)
    ]
    ++ pkgs.lib.optional (aihcRelease != null) aihcRelease;
  # The environment of each shell.
  environment =
    wasmEnvironment
    // {
      # The install tests preprocess a .hsc fixture with the standalone
      # hsc2hs. The GHC wrapper adds the C flags and include directory of GHC.
      AIHC_HSC2HS = "${pkgs.haskellPackages.hsc2hs}/bin/hsc2hs";
      # aihc archives objects with llvm-ar, and the version of the archiver
      # is a part of the key of each store package. The bintools wrapper has
      # ar, but no llvm-ar. Without this variable, aihc took llvm-ar from the
      # host system. Then two machines gave different keys for the same
      # store package, and a host upgrade changed all keys.
      AIHC_LLVM_AR = "${pkgs.llvmPackages.bintools-unwrapped}/bin/llvm-ar";
      # The foreign-target tests archive their objects with llvm-ar. Thus,
      # the LLVM tools must come before the GNU binutils of the C compiler.
      # aihc gives no Nix flags to the C compiler, so CPATH and LIBRARY_PATH
      # give it the C libraries that the packages of the plan link.
      shellHook = ''
        export PATH=${pkgs.llvmPackages.bintools}/bin:${pkgs.llvmPackages.clang}/bin:$PATH
        export CPATH="${pkgs.lib.makeSearchPathOutput "dev" "include" ciLibraries}''${CPATH:+:$CPATH}"
        export LIBRARY_PATH="${pkgs.lib.makeLibraryPath ciLibraries}''${LIBRARY_PATH:+:$LIBRARY_PATH}"
      '';
    };
  # The shell of the justfile. cabal-gild formats the Cabal files.
  default = pkgs.mkShell (environment
    // {
      nativeBuildInputs = [pkgs.pkg-config];
      packages = tools ++ [pkgs.haskellPackages.cabal-gild];
    });
  # The system C libraries that Stackage packages need.
  stackageLibraries = import ./stackage-libraries.nix pkgs;
in {
  inherit default;
  # The shell to build Stackage packages with aihc. It adds the system C
  # libraries of the packages to the default shell. aihc reads the
  # pkgconfig-depends flags from pkg-config, and the C compiler finds the
  # extra-libraries through CPATH and LIBRARY_PATH.
  stackage = pkgs.mkShell (environment
    // {
      nativeBuildInputs = [pkgs.pkg-config];
      buildInputs = stackageLibraries;
      # scripts/stackage-build.py stops when this variable is not set.
      AIHC_STACKAGE_SHELL = "1";
      packages = tools;
      shellHook =
        environment.shellHook
        + ''
          export CPATH="${pkgs.lib.makeSearchPathOutput "dev" "include" stackageLibraries}:$CPATH"
          export LIBRARY_PATH="${pkgs.lib.makeLibraryPath stackageLibraries}:$LIBRARY_PATH"
        '';
    });
  # The shell of scripts/ci-aihc-tests.sh.
  ci = pkgs.mkShell (environment
    // {
      packages = tools;
      # A missing engine tool is a test failure, not a skipped test.
      AIHC_REQUIRE_ENGINE_TESTS = "1";
    });
}
