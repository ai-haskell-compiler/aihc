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
    # An earlier commit of this repository. The check builds of the Haskell
    # packages reuse its build directories, so a change compiles only the
    # modules that it affects. The Nix Baseline Update workflow moves it to
    # the newest main. An old baseline is still correct, but the compilers
    # must compile more modules. A Git fetch gives the same tree with each
    # Nix version. A GitHub tarball input did not.
    baselineRoot = builtins.fetchGit {
      url = "https://github.com/ai-haskell-compiler/aihc";
      inherit (builtins.fromJSON (builtins.readFile ./scripts/nix/baseline.json)) rev;
      shallow = true;
    };
    baselineSources = import ./scripts/nix/sources.nix {root = baselineRoot.outPath;};
    haskell = import ./scripts/nix/haskell-packages.nix {
      inherit (core) projectHsPackages;
      inherit sources baselineSources;
    };
    docs = import ./scripts/nix/docs.nix {};
    mkWasiSysroot = import ./scripts/nix/wasi-sysroot.nix;
    mkEditorGrammars = import ./scripts/nix/editor-grammars.nix;
    mkLirExtension = import ./scripts/nix/vscode-lir.nix;
    mkPackages = import ./scripts/nix/packages.nix {
      inherit mkEditorGrammars mkLirExtension;
    };
    mkApps = import ./scripts/nix/apps.nix {
      inherit (haskell) mkHsPkgs;
      inherit mkWasiSysroot;
    };
    mkChecks = import ./scripts/nix/checks.nix {
      inherit (core) projectHsPackages;
      inherit sources baselineSources mkWasiSysroot mkEditorGrammars mkLirExtension;
      inherit (haskell) mkHsPkgsForChecks;
      inherit (docs) mkManual;
    };
    mkAihcRelease = import ./scripts/nix/aihc-release.nix;
    # The release executable exists only for some systems.
    aihcReleaseFor = pkgs: let
      release = mkAihcRelease pkgs;
    in
      pkgs.lib.optionalAttrs (release != null) {aihc-release = release;};
    mkDevShells = import ./scripts/nix/dev-shells.nix {
      inherit mkWasiSysroot;
      inherit (haskell) mkHsPkgs;
    };
  in {
    packages = core.forAllSystems (pkgs: mkPackages pkgs // (mkChecks pkgs).packages // aihcReleaseFor pkgs);

    formatter = core.forAllSystems (pkgs: pkgs.alejandra);

    apps = core.forAllSystems mkApps;

    checks = core.forAllSystems (pkgs: (mkChecks pkgs).checks // aihcReleaseFor pkgs);

    devShells = core.forAllSystems mkDevShells;
  };
}
