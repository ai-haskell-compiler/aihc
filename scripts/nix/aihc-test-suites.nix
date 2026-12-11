# Build and run the test suites of the project packages with a released
# aihc, not with GHC.
#
# aihc-lock.nix builds the core and Hackage packages of each test lock, one
# derivation for each package. Thus a change to a lock builds only the
# packages that changed. A change to local Haskell sources builds none of
# them.
#
# Each package with a test suite has one more derivation. It runs
# `aihc test PACKAGE --locked --offline` with a writable store that has
# links to the entries of its lock, and with the Hackage releases of its
# lock in the aihc cache.
#
# The aihc.lock file of each package gives its plan for each platform. After
# a change to a lock, the lock must have the sha256, cabal-sha256, and
# depends keys of each entry. `aihc plan PACKAGE --update-package PACKAGE`
# writes them.
{
  pkgs,
  # The released aihc that builds the test suites, or null on a system
  # without a release.
  aihc,
  # cabal.project, the cabal files, and the aihc.lock files.
  planSource,
  # A function that selects the sources and fixtures for the test packages.
  testSource,
}: let
  inherit (pkgs.stdenv.hostPlatform) system;

  # The systems that have a plan in the lock files and a release.
  supported = builtins.elem system ["aarch64-darwin" "x86_64-linux"] && aihc != null;

  # The C libraries that the packages of the plans link: libffi for
  # the aihc tests, zlib for zlib, and curses for terminfo.
  systemLibraries = [pkgs.libffi pkgs.zlib pkgs.ncurses];

  lockPackages = import ./aihc-lock.nix {
    inherit pkgs aihc systemLibraries;
  };
  inherit (lockPackages) platform;

  # -Wall -Werror makes each warning of the local packages an error. aihc
  # 0.3.6 gives false unused-binds warnings for a function with more than
  # one equation, and a missing-signatures warning for the generated entry
  # module. Remove the three -Wno options when the release has the
  # corrections.
  buildOptions = "--locked --offline --target ${platform.target} --build-root \"$TMPDIR/build\" -O0 -Wall -Werror -Wno-unused-top-binds -Wno-unused-local-binds -Wno-missing-signatures";

  # The packages whose test suites run. The aihc-tests job of CI runs the
  # test suites of the aihc package. A package can give a setup command that
  # runs before its test suite. A package with sdist = true is for Hackage.
  # Its test suite runs on the files of its source distribution, not on the
  # files of the checkout.
  testedPackages = [
    {
      name = "aihc-resolve";
      directory = "components/aihc-resolve";
      sdist = true;
    }
    {
      name = "aihc-tc";
      directory = "components/aihc-tc";
    }
    {
      name = "aihc-testing";
      directory = "tooling/aihc-testing";
    }
    {
      name = "aihc-haddock";
      directory = "bin/aihc-haddock";
    }
  ];

  # The packages of the lock of a test package.
  lockOf = package: lockPackages.forLock "${planSource}/${package.directory}/aihc.lock";

  # The directories of the project packages in the lock of a package. A
  # test suite compiles them from source, so the test source must have them.
  projectPackageDirectory = name: let
    directories = builtins.filter (directory: builtins.pathExists "${planSource}/${directory}/${name}.cabal") (
      map (prefix: "${prefix}/${name}") ["bin" "components" "tooling" "core-libs"]
    );
  in
    if directories == []
    then throw "aihc-test-suites: no project package ${name}"
    else builtins.head directories;
  localDirectories = package: let
    lock = builtins.fromTOML (builtins.readFile "${planSource}/${package.directory}/aihc.lock");
    entries = builtins.filter (entry: entry.source == "local") lock.platforms.${platform.lockPlatform};
  in
    map (entry: projectPackageDirectory entry.name) entries;
  testDirectories = package: pkgs.lib.unique ([package.directory] ++ localDirectories package);

  # The unpacked source distribution of a package. It has only the files
  # that the cabal file lists. cabal check also examines the cabal file.
  # The sdist and check commands do not use GHC or the network.
  sourceDistribution = package:
    pkgs.runCommand "${package.name}-sdist" {
      nativeBuildInputs = [pkgs.cabal-install];
    } ''
      export HOME="$TMPDIR"
      cp -R --no-preserve=mode ${testSource [package.directory]}/${package.directory} "$TMPDIR/package"
      cd "$TMPDIR/package"
      cabal check
      cabal sdist --output-directory "$TMPDIR/sdist"
      mkdir "$out"
      tar -xzf "$TMPDIR/sdist/${package.name}-"*.tar.gz -C "$out" --strip-components=1
    '';

  # Replace the files of a package with the files of its source
  # distribution. The lock is not in the source distribution, so the
  # command keeps it.
  useSourceDistribution = package: ''
    cp ${package.directory}/aihc.lock "$TMPDIR/${package.name}.lock"
    rm -rf ${package.directory}
    cp -R --no-preserve=mode ${sourceDistribution package} ${package.directory}
    cp "$TMPDIR/${package.name}.lock" ${package.directory}/aihc.lock
  '';

  # Each package has its own derivation. Nix runs these derivations at the
  # same time. Each derivation gets only the sources of its package and of
  # the project packages in its lock. Thus a change to one package runs only
  # the test suites that use it.
  testSuite = package:
    lockPackages.runAihc "aihc-test-suite-${package.name}" ''
      ${(lockOf package).cache}
      cp -R --no-preserve=mode ${testSource (testDirectories package)} "$TMPDIR/source"
      # The entries of the dependencies are links. The test writes the
      # entries of the local packages beside them.
      cp -R --no-preserve=mode ${(lockOf package).store} "$TMPDIR/store"
      cd "$TMPDIR/source"
      ${pkgs.lib.optionalString (package.sdist or false) (useSourceDistribution package)}
      echo "Testing ${package.name}"
      ${package.setup or ""}
      time timeout 1800 aihc test ${package.name} ${buildOptions} --store "$TMPDIR/store" \
        --test-option=--hide-successes --test-option=--hide-progress \
        --test-option=--num-threads --test-option=4
      touch "$out"
    '';

  testSuites = pkgs.linkFarm "aihc-test-suites" (map (package: {
      inherit (package) name;
      path = testSuite package;
    })
    testedPackages);

  # The aihc-haddock executable, built by the released aihc. The check shows
  # that a local package builds on top of the packages of its lock.
  aihcHaddock = let
    package = {
      name = "aihc-haddock";
      directory = "bin/aihc-haddock";
    };
  in
    lockPackages.buildPackage {
      inherit (package) name;
      src = testSource (testDirectories package);
      input = package.name;
      lockFile = "${planSource}/${package.directory}/aihc.lock";
    };
  # The aihc-dev executable, built by the released aihc. The manual uses its
  # pipeline-examples command. `aihc-dev explore` embeds the TextMate
  # grammars, so the source has them.
  aihcDev = let
    package = {
      name = "aihc-dev";
      directory = "bin/aihc-dev";
    };
  in
    lockPackages.buildPackage {
      inherit (package) name;
      src = testSource (testDirectories package ++ ["editors/grammars/syntaxes"]);
      input = package.name;
      lockFile = "${planSource}/${package.directory}/aihc.lock";
      executables = ["aihc-dev"];
    };
in
  pkgs.lib.optionalAttrs supported {
    aihc-test-suites = testSuites;
    aihc-haddock = aihcHaddock;
    aihc-dev = aihcDev;
  }
