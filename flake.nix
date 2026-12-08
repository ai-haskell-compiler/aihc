{
  description = "aihc development flake";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };

  outputs = {
    self,
    nixpkgs,
  }: let
    root = ./.;
    core = import ./scripts/nix/core.nix {inherit nixpkgs;};
    sources = import ./scripts/nix/sources.nix {inherit root;};
    docs = import ./scripts/nix/docs.nix {};
    mkWasiSysroot = import ./scripts/nix/wasi-sysroot.nix;
    mkEditorGrammars = import ./scripts/nix/editor-grammars.nix;
    mkLirExtension = import ./scripts/nix/vscode-lir.nix;
    mkPackages = import ./scripts/nix/packages.nix {
      inherit mkEditorGrammars mkLirExtension;
    };
    mkApps = import ./scripts/nix/apps.nix {
      inherit (core) projectHsPackages;
      inherit mkWasiSysroot mkAihcCompiler;
    };
    mkChecks = import ./scripts/nix/checks.nix {
      inherit (core) projectHsPackages;
      inherit sources mkWasiSysroot mkEditorGrammars mkLirExtension mkAihcRelease mkAihcCompiler;
      inherit (docs) mkManual;
    };
    # aihc-release.nix is the one place that gives the version of the
    # released aihc. The other Nix files get the release from here. CI keys
    # its aihc build cache on the hash of that file, so change the file only
    # for a new release.
    mkAihcRelease = import ./scripts/nix/aihc-release.nix;
    # The release executable exists only for some systems.
    aihcReleaseFor = pkgs: let
      release = mkAihcRelease pkgs;
    in
      pkgs.lib.optionalAttrs (release != null) {aihc-release = release;};
    # The aihc and aihc-dev of this repository, built by the released aihc.
    # It is null on a system without a release.
    mkAihcCompiler = pkgs:
      import ./scripts/nix/aihc-compiler.nix {
        inherit pkgs;
        aihc = mkAihcRelease pkgs;
        wasmSysroot = mkWasiSysroot pkgs;
        planSource = sources.projectPlanSrc pkgs;
        packageSource = directories: sources.projectTestSrc directories pkgs;
      };
    # happy, built by the released aihc. It exists only on a system with a
    # release.
    aihcHappyFor = pkgs: let
      release = mkAihcRelease pkgs;
    in
      pkgs.lib.optionalAttrs (release != null) {
        happy = import ./scripts/nix/aihc-happy.nix {
          inherit pkgs;
          aihc = release;
        };
      };
    aihcCompilerFor = pkgs: let
      compiler = mkAihcCompiler pkgs;
    in
      pkgs.lib.optionalAttrs (compiler != null) compiler;
    mkDevShells = import ./scripts/nix/dev-shells.nix {
      inherit mkWasiSysroot mkEditorGrammars mkAihcRelease;
    };
  in {
    packages = core.forAllSystems (pkgs: mkPackages pkgs // (mkChecks pkgs).packages // aihcReleaseFor pkgs // aihcCompilerFor pkgs // aihcHappyFor pkgs);

    formatter = core.forAllSystems (pkgs: pkgs.alejandra);

    apps = core.forAllSystems mkApps;

    checks = core.forAllSystems (pkgs: (mkChecks pkgs).checks // aihcReleaseFor pkgs);

    devShells = core.forAllSystems mkDevShells;
  };
}
