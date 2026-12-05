{
  projectHsPackages,
  sources,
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
    in
      applyHaddockMode hsLib haddockMode checksAdjusted;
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
          # The pinned package set has crypton-x509-system 1.6.x. This version
          # reads an empty SSL_CERT_FILE as a file name and trusts no certificate.
          # aihc-http requires crypton-x509-system >= 1.10.2. That version needs
          # crypton 2, the newer X.509 packages, and tls 2.5 below. The versions
          # are the same as in the aihc.lock files.
          # Remove these overrides once the package set has these versions.
          crypton = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "crypton";
            ver = "2.2.6";
            sha256 = "11anwn27kvy8h4rf04dx4bs01hliql64mp19iawdwf3g39fx8prf";
          } {});
          # Revision 4 permits tls 2.5 and crypton-x509-system 1.10.
          crypton-connection = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "crypton-connection";
            ver = "0.4.6";
            sha256 = "0q1h8npbka73nkgf7hp24w4yfd12bf91psvayrqi22js830cdrq7";
            rev = {
              revision = "4";
              sha256 = "5e47c9ff31a365ca56e3c7eea23087ad4574b9b5e2fbfd6ba500ed72e5fa8341";
            };
          } {});
          crypton-x509 = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "crypton-x509";
            ver = "1.11.1";
            sha256 = "0a46qsrnlsdn4bzsi9aidpmhmi8866sxyxybmka29y3rr9b9c3hn";
          } {});
          crypton-x509-store = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "crypton-x509-store";
            ver = "1.10.2";
            sha256 = "11irx4z2rzvwhflhnkh58dvcfh98i29fsvqhqg4hc86m0cd7hldz";
          } {});
          crypton-x509-system = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "crypton-x509-system";
            ver = "1.10.2";
            sha256 = "007nqiawmdv6w7xjpax5j0rvaki5w57a89jjij53854w5vkpbm5x";
          } {});
          crypton-x509-validation = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "crypton-x509-validation";
            ver = "1.11.0";
            sha256 = "03syxmd1n836s223a4ijp4clhw0vpzvzplblfb3izm4i5siq9jgl";
          } {});
          ech-config = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "ech-config";
            ver = "0.0.2";
            sha256 = "158jbm4ks60brq9n3j0n3pf5v10h35wyyf021hvlsby3y89sy2a5";
          } {});
          hpke = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "hpke";
            ver = "0.4.0";
            sha256 = "1dbg970x607xgl40g83c8bxprb2kpgdlkdr1181wwj4jaqcig1lc";
          } {});
          tls = mkHackageLibrary hsLib (final.callHackageDirect {
            pkg = "tls";
            ver = "2.5.5";
            sha256 = "1j6cjv77g54vj2l1qvmvbrqx8hnzwyqlm1v51vcsi2rcjymp5q7y";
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

  mkHsPkgsForChecks = pkgs:
    mkHsPkgsVariant pkgs {
      enableSeparateIntermediates = true;
      warningsAsErrors = true;
    };
}
