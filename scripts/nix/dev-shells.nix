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
      # tooling/aihc-testing binds to libffi.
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
in {
  inherit default;
  # The shell of scripts/ci-aihc-tests.sh.
  ci = pkgs.mkShell (environment
    // {
      packages = tools;
      # A missing engine tool is a test failure, not a skipped test.
      AIHC_REQUIRE_ENGINE_TESTS = "1";
    });
}
