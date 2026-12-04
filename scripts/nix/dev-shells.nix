{
  mkHsPkgs,
  mkWasiSysroot,
  mkEditorGrammars,
}: pkgs: let
  hsPkgs = mkHsPkgs pkgs;
  wasmEnvironment = {
    AIHC_WASM_CLANG = "${pkgs.llvmPackages.clang-unwrapped}/bin/clang";
    AIHC_WASM_SYSROOT = mkWasiSysroot pkgs;
  };
  default = pkgs.mkShell (wasmEnvironment
    // {
      nativeBuildInputs = [pkgs.pkg-config];
      buildInputs = [
        hsPkgs.ghc
        pkgs.cabal-install
        pkgs.haskellPackages.cabal-gild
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
        pkgs.lz4
        pkgs.python3Packages.mkdocs-material
      ];
    });
in {
  inherit default;
  # The shell of scripts/ci-cabal-tests.sh. It has the same tools as the
  # Nix checks that the script replaces.
  ci = pkgs.mkShell (wasmEnvironment
    // {
      inputsFrom = [default];
      packages = [(mkEditorGrammars pkgs)];
      # A missing engine tool is a test failure, not a skipped test.
      AIHC_REQUIRE_ENGINE_TESTS = "1";
      # The install tests preprocess a .hsc fixture with the standalone
      # hsc2hs. The GHC wrapper adds the C flags and include directory of GHC.
      AIHC_HSC2HS = "${pkgs.haskellPackages.hsc2hs}/bin/hsc2hs";
      # The foreign-target tests archive their objects with llvm-ar. Thus,
      # the LLVM tools must come before the GNU binutils of the C compiler.
      shellHook = ''
        export PATH=${pkgs.llvmPackages.bintools}/bin:${pkgs.llvmPackages.clang}/bin:$PATH
      '';
    });
}
