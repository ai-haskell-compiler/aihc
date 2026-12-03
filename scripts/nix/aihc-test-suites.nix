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
  # aihc-testing, zlib for zlib, and curses for terminfo.
  systemLibraries = [pkgs.libffi pkgs.zlib pkgs.ncurses];

  lockPackages = import ./aihc-lock.nix {
    inherit pkgs aihc systemLibraries;
  };
  inherit (lockPackages) platform;

  buildOptions = "--locked --offline --target ${platform.target} --build-root \"$TMPDIR/build\" -O0";

  # The packages whose test suites run. The test suites of the aihc package
  # still build with GHC in the aihc-tests check. A package can give a
  # setup command that runs before its test suite.
  testedPackages = [
    {
      name = "aihc-resolve";
      directory = "components/aihc-resolve";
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
      name = "aihc-hackage";
      directory = "tooling/aihc-hackage";
    }
    {
      name = "aihc-hackage-fetch";
      directory = "tooling/aihc-hackage-fetch";
    }
    {
      name = "aihc-package-plan";
      directory = "tooling/aihc-package-plan";
    }
    {
      name = "aihc-haddock";
      directory = "bin/aihc-haddock";
    }
  ];

  # The packages of the lock of a test package.
  lockOf = package: lockPackages.forLock "${planSource}/${package.directory}/aihc.lock";

  buildWithRelease = name: lock: command:
    pkgs.runCommandCC name {
      # aihc compiles C with clang and archives with the LLVM tools. Some
      # Hackage dependencies have Happy or Alex sources, as the grammar of
      # pretty-show, a dependency of hedgehog.
      nativeBuildInputs = [
        aihc
        pkgs.coreutils
        pkgs.llvmPackages.bintools
        pkgs.llvmPackages.clang
        pkgs.haskellPackages.happy
        pkgs.haskellPackages.alex
      ];
    } ''
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      export AIHC_HSC2HS=${pkgs.haskellPackages.hsc2hs}/bin/hsc2hs
      export HOME="$TMPDIR"
      export XDG_CACHE_HOME="$TMPDIR/cache"
      ${lock.cache}
      # The C libraries of the packages.
      export CPATH="${pkgs.lib.makeSearchPathOutput "dev" "include" systemLibraries}''${CPATH:+:$CPATH}"
      export LIBRARY_PATH="${pkgs.lib.makeLibraryPath systemLibraries}''${LIBRARY_PATH:+:$LIBRARY_PATH}"
      # Use the core libraries that the released compiler includes.
      unset AIHC_CORE_LIBS_ROOT
      ${command}
    '';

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

  # Each package has its own derivation. Nix runs these derivations at the
  # same time. Each derivation gets only the sources of its package and of
  # the project packages in its lock. Thus a change to one package runs only
  # the test suites that use it.
  testSuite = package:
    buildWithRelease "aihc-test-suite-${package.name}" (lockOf package) ''
      cp -R --no-preserve=mode ${testSource (testDirectories package)} "$TMPDIR/source"
      # The entries of the dependencies are links. The test writes the
      # entries of the local packages beside them.
      cp -R --no-preserve=mode ${(lockOf package).store} "$TMPDIR/store"
      cd "$TMPDIR/source"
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
in
  pkgs.lib.optionalAttrs supported {
    aihc-test-suites = testSuites;
  }
