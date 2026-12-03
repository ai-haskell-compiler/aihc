{
  projectHsPackages,
  sources,
  # The sources of an earlier commit, or null. The check builds of the
  # project packages start from the build directories of that commit.
  baselineSources ? null,
}: let
  checkedPackageNames = [
    "aihc"
    "aihc-haddock"
    "aihc-play"
    "aihc-resolve"
    "aihc-tc"
    "aihc-testing"
  ];

  componentSpecs = {
    aihc-resolve = {
      src = sources.resolveSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-tc = {
      src = sources.tcSrc;
      cabal2nixOptions = {
        extraCabal2nixOptions = "--flag fuzz --subpath components/aihc-tc";
        srcModifier = src: src;
      };
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-prim = {
      src = sources.primSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-rts = {
      src = sources.rtsSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-heap = {
      src = sources.heapSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-internal = {
      src = sources.internalSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-template-haskell = {
      src = sources.templateHaskellSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-testing = {
      src = sources.testingSrc;
      cabal2nixOptions = {
        extraCabal2nixOptions = "--subpath tooling/aihc-testing";
        srcModifier = src: src;
      };
      # The package has "extra-libraries: ffi". cabal2nix makes an argument
      # with this name.
      systemLibraries = pkgs: {ffi = pkgs.libffi;};
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-resolve-tooling-common = {
      src = sources.resolveToolingCommonSrc;
      cabal2nixOptions = {
        extraCabal2nixOptions = "--subpath tooling/aihc-resolve-tooling-common";
        srcModifier = src: src;
      };
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-tc-tooling-common = {
      src = sources.tcToolingCommonSrc;
      cabal2nixOptions = {
        extraCabal2nixOptions = "--subpath tooling/aihc-tc-tooling-common";
        srcModifier = src: src;
      };
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc = {
      src = sources.aihcSrc;
      cabal2nixOptions = {
        extraCabal2nixOptions = "--subpath bin/aihc";
        srcModifier = src: src;
      };
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-haddock = {
      src = sources.haddockSrc;
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
    aihc-play = {
      src = sources.playSrc;
      cabal2nixOptions = {
        extraCabal2nixOptions = "--subpath bin/aihc-play";
        srcModifier = src: src;
      };
      disableProfiling = true;
      optimizeForChecks = true;
      supportsDocs = false;
      supportsCoverage = false;
    };
  };

  enableCoverageWithExport = hsLib: drv:
    hsLib.overrideCabal drv (old: {
      configureFlags = (old.configureFlags or []) ++ ["--enable-coverage"];
      testFlags = (old.testFlags or []) ++ ["--hide-successes" "--hedgehog-tests" "10000"];
      preCheck =
        (old.preCheck or "")
        + ''
          # GHC 9.12: test-suite mix files land in dist/build/<comp>/<comp>-tmp/extra-compilation-artifacts/
          # but hpc markup only searches dist/build/extra-compilation-artifacts/hpc/vanilla/mix/.
          # Copy all vanilla mix files from component build dirs into the searched location.
          target_mix=dist/build/extra-compilation-artifacts/hpc/vanilla/mix
          mkdir -p "$target_mix"
          while IFS= read -r mix_file; do
            rel="''${mix_file##*/extra-compilation-artifacts/hpc/vanilla/mix/}"
            pkg_dir="$target_mix/$(dirname "$rel")"
            mkdir -p "$pkg_dir"
            cp "$mix_file" "$pkg_dir/" 2>/dev/null || true
          done < <(find dist/build -path "*/extra-compilation-artifacts/hpc/vanilla/mix/*.mix" 2>/dev/null)
        '';
      postInstall =
        (old.postInstall or "")
        + ''
          # Export HPC coverage data.
          if [ -d dist/hpc ]; then
            mkdir -p "$out/hpc"
            cp -r dist/hpc/* "$out/hpc/"
          fi

          target_mix=dist/build/extra-compilation-artifacts/hpc/vanilla/mix
          if [ -d "$target_mix" ]; then
            mkdir -p "$out/hpc/vanilla/mix"
            cp -r "$target_mix"/* "$out/hpc/vanilla/mix/"
          fi
        '';
    });

  applyHaddockMode = hsLib: mode: drv:
    if mode == "do"
    then hsLib.doHaddock drv
    else if mode == "dont"
    then hsLib.dontHaddock drv
    else drv;

  isOverridableHaskellDrv = pkgs: drv:
    pkgs.lib.isDerivation drv && drv.isHaskellLibrary or false;

  disableUpstreamChecks = pkgs: hsLib: localPackageNames: _final: prev:
    builtins.mapAttrs (
      name: drv:
        if builtins.elem name localPackageNames || !(isOverridableHaskellDrv pkgs drv)
        then drv
        else
          hsLib.dontCheck
          (hsLib.dontHaddock
            (hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling drv)))
    )
    prev;

  mkHackageLibrary = hsLib: drv:
    hsLib.dontCheck (hsLib.dontHaddock (
      hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling drv)
    ));
in rec {
  # Hackage dependencies whose build settings need manual adjustment.
  hackageDepTestFixes = pkgs: _final: prev: {
    network = pkgs.haskell.lib.dontCheck prev.network;
  };

  mkHsPkgsVariant = pkgs: {
    disableOptimization ? false,
    enableDocs ? false,
    enableCoverage ? false,
    enableSeparateIntermediates ? false,
    warningsAsErrors ? false,
    # The package set of the baseline sources, or null. Each checked package
    # copies the build directory of its baseline package before it builds.
    # GHC then compiles again only the modules whose source, flags or
    # dependency interfaces changed. A wrong baseline cannot change the
    # result: it can only make GHC compile more modules.
    previousPackages ? null,
  }: let
    hsLib = pkgs.haskell.lib;
    localPackageNames = (builtins.attrNames componentSpecs) ++ ["aihc-hackage" "aihc-hackage-fetch" "aihc-http" "aihc-package-plan"];
    enableWarningsAsErrors = drv:
      if warningsAsErrors
      then
        hsLib.overrideCabal drv (old: {
          configureFlags = (old.configureFlags or []) ++ ["--ghc-options=-Werror"];
        })
      else drv;

    # A checked package has two derivations. `name` builds the library and
    # the executables. `name-tests` starts from the build directory of
    # `name` and adds the test suites. Thus a derivation that needs only the
    # compiler, such as a core library store, does not wait for the test
    # suites to compile and link.
    mkComponent = final: withTests: name: spec: let
      prepareChecks = enableSeparateIntermediates && builtins.elem name checkedPackageNames;
      baseDrv =
        final.callCabal2nixWithOptions
        name
        (spec.src pkgs)
        (spec.cabal2nixOptions or "")
        ((spec.systemLibraries or (_: {})) pkgs);
      profilingAdjusted =
        if spec.disableProfiling
        then hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling baseDrv)
        else baseDrv;
      linkingAdjusted =
        if enableSeparateIntermediates
        then
          hsLib.dontHaddock (
            hsLib.overrideCabal profilingAdjusted (_old: {
              # Darwin loads shared Haskell libraries for Template Haskell.
              # Other check executables use static Haskell libraries.
              # The checks do not use Haskell API documentation.
              enableSharedLibraries = pkgs.stdenv.hostPlatform.isDarwin;
            })
          )
        else profilingAdjusted;
      optimizationAdjusted =
        if disableOptimization && spec.optimizeForChecks
        then hsLib.disableOptimization linkingAdjusted
        else linkingAdjusted;
      coverageAdjusted =
        if enableCoverage && spec.supportsCoverage
        then enableCoverageWithExport hsLib optimizationAdjusted
        else optimizationAdjusted;
      warningsAdjusted = enableWarningsAsErrors coverageAdjusted;
      intermediatesAdjusted =
        if prepareChecks
        then
          hsLib.dontHaddock (
            hsLib.overrideCabal warningsAdjusted (old: {
              doInstallIntermediates = true;
              enableSeparateIntermediatesOutput = true;
              # Cabal computes the unit id of the library from the
              # configuration, and --enable-tests changes it. A new unit id
              # makes GHC compile every module again. A fixed id lets the
              # tests derivation reuse the library of `name`.
              configureFlags = (old.configureFlags or []) ++ ["--ipid=${name}-checks"];
            })
          )
        else warningsAdjusted;
      checksAdjusted =
        if withTests
        then
          hsLib.overrideCabal intermediatesAdjusted (old: {
            # Build test components into the reusable intermediates, but leave
            # execution to the independently scheduled check derivations.
            doCheck = true;
            testFlags = ["--pattern" "__nix-build-tests-without-running__"];
            # The suites build their test trees before the pattern applies,
            # and the aihc suite reads the shared eval fixture directory for
            # that. The package source does not carry the fixtures; the check
            # derivations do. An empty directory keeps the tree construction
            # independent of fixture edits.
            preCheck =
              (old.preCheck or "")
              + ''
                export AIHC_EVAL_FIXTURES="$TMPDIR/empty-eval-fixtures"
                mkdir -p "$AIHC_EVAL_FIXTURES"
              '';
            # The library and the executables are already in the build
            # directory of the package without tests.
            previousIntermediates = final.${name}.intermediates;
          })
        else hsLib.dontCheck intermediatesAdjusted;
      haddockMode =
        if enableDocs
        then
          if spec.supportsDocs
          then "do"
          else "dont"
        else "leave";
      plain = applyHaddockMode hsLib haddockMode checksAdjusted;
      previous = previousPackages."${name}-tests";
      # When the package and its dependencies are the same as in the
      # baseline, the plain derivation is the baseline derivation, and the
      # Nix cache has it. Only a changed package builds again. The tests
      # derivation of an unchanged package is then also the same as in the
      # baseline.
      usePrevious =
        !withTests
        && prepareChecks
        && previousPackages != null
        && previousPackages ? "${name}-tests"
        && plain.drvPath != previousPackages.${name}.drvPath;
    in
      if usePrevious
      then
        hsLib.overrideCabal plain (_old: {
          previousIntermediates = previous.intermediates;
        })
      else plain;
  in
    (projectHsPackages pkgs).override {
      overrides = final: prev:
        disableUpstreamChecks pkgs hsLib localPackageNames final prev
        // hackageDepTestFixes pkgs final prev
        // {
          aihc-cpp = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "aihc-cpp";
            ver = "2.0.0.2";
            sha256 = "0z69c3x37ad761x784zqq7i8sgmpngdi52mmjk5zq9px2z3wczas";
          } {});
          aihc-parser = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "aihc-parser";
            ver = "7.1.0.1";
            sha256 = "0ig9l5h636zsygj8bmzdf4z689pxkpx4wvrbgsyb4lbd4wfcmcx7";
          } {});
          aihc-cabal-syntax = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "aihc-cabal-syntax";
            ver = "2.0.0.0";
            sha256 = "07h6l6q9bww86n2lrcniydlfaxfzrwd9dc826g9jfxdhkvz884iy";
          } {});
          # The pinned package set has monoidmap 0.0.x.
          # Remove these overrides once the package set has monoidmap >= 0.2.0.0.
          monoidmap = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "monoidmap";
            ver = "0.2.0.0";
            sha256 = "04a9ps4qnpmijja5fmsza9fv13washy6ngyx6cj7s5hnsljgrm70";
          } {});
          monoidmap-internal = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "monoidmap-internal";
            ver = "0.5.2.0";
            sha256 = "12s6dgcrpwplm12jjvxk4dxq1j206iyfs5jsx5wl64j08ly5yirv";
          } {});
          # The pinned package set has http-client-tls 0.3.x.
          # Remove this override once the package set has http-client-tls >= 0.4.
          http-client-tls = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "http-client-tls";
            ver = "0.4.0";
            sha256 = "1qgwh3zip36pbjn7c5pn1l6zv044d6l77mnariz66bdhwy9hrx1s";
          } {});
          aihc-hackage = hsLib.dontCheck (hsLib.dontHaddock (
            hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling (
              final.callCabal2nix "aihc-hackage" (sources.hackageSrc pkgs) {}
            ))
          ));
          aihc-hackage-fetch = hsLib.dontCheck (hsLib.dontHaddock (
            hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling (
              final.callCabal2nix "aihc-hackage-fetch" (sources.hackageFetchSrc pkgs) {}
            ))
          ));
          aihc-http = hsLib.dontCheck (hsLib.dontHaddock (
            hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling (
              final.callCabal2nix "aihc-http" (sources.httpSrc pkgs) {}
            ))
          ));
          aihc-package-plan = hsLib.dontCheck (hsLib.dontHaddock (
            hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling (
              final.callCabal2nix "aihc-package-plan" (sources.packagePlanSrc pkgs) {}
            ))
          ));
        }
        // builtins.mapAttrs (mkComponent final false) componentSpecs
        // pkgs.lib.optionalAttrs enableSeparateIntermediates (
          pkgs.lib.mapAttrs' (name: spec: pkgs.lib.nameValuePair "${name}-tests" (mkComponent final true name spec))
          (pkgs.lib.filterAttrs (name: _: builtins.elem name checkedPackageNames) componentSpecs)
        );
    };

  mkHsPkgs = pkgs: mkHsPkgsVariant pkgs {};

  mkHsPkgsForChecks = pkgs: let
    options = {
      enableSeparateIntermediates = true;
      warningsAsErrors = true;
    };
    # The same package set, built from the baseline sources and with no
    # baseline of its own. Its outputs change only when the baseline
    # commit, nixpkgs or this Nix code changes, so the Nix cache has them.
    baseline = import ./haskell-packages.nix {
      inherit projectHsPackages;
      sources = baselineSources;
    };
  in
    mkHsPkgsVariant pkgs (options
      // pkgs.lib.optionalAttrs (baselineSources != null) {
        previousPackages = baseline.mkHsPkgsVariant pkgs options;
      });
}
