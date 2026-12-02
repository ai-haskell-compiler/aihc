# Build and run the test suites of the project packages with a released
# aihc, not with GHC.
#
# Three derivations do the work:
#
# * The Hackage sources: a fixed-output derivation that runs
#   `aihc plan PACKAGE --locked` for each package. Planning downloads each
#   release of the plan, and a locked plan reads only answers that do not
#   change: the release archives and the cabal files at their locked
#   revisions. The output is the part of the aihc cache that holds them.
# * The dependency store: compile the core and Hackage libraries in the
#   test locks. Changes to local Haskell sources do not change this store.
# * The test suites: one derivation for each package. Each derivation runs
#   `aihc test PACKAGE --locked --offline` with a writable copy of the store
#   and the Hackage cache.
#
# The aihc.lock file of each package gives its plan for each platform. After
# a change to a lock, set the hash of each system to the empty string,
# build the sources, and copy the hash that Nix reports.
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

  # The aihc target of each system that has a plan in the lock files.
  targets = {
    aarch64-darwin = {
      target = "apple-arm64";
      lockPlatform = "osx-aarch64";
    };
    x86_64-linux = {
      target = "linux-amd64";
      lockPlatform = "linux-x86_64";
    };
  };

  # The hash of the Hackage sources of the plans of each system.
  sourcesHashes = {
    aarch64-darwin = "sha256-G00gxa7irObuiP+RDmIU9i3dNhXtt9p285g5pu0gKfA=";
    x86_64-linux = "sha256-Bobbw8LYKFUeHKG3nKrKvoan10PIEDRYzlkoOEZN9aw=";
  };

  # The project packages that have a test suite and a plan with Hackage
  # packages, as their aihc.lock files give it.
  packages = [
    "aihc-resolve"
    "aihc-tc"
    "aihc-testing"
    "aihc-hackage"
    "aihc-hackage-fetch"
    "aihc-package-plan"
    "aihc-haddock"
    "aihc-play"
    "aihc"
  ];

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
    {
      # The suite reads the core libraries from a store. The store of the
      # test run has them.
      name = "aihc-play";
      directory = "bin/aihc-play";
      setup = ''
        export AIHC_PLAY_STORE="$TMPDIR/store"
      '';
    }
  ];

  platform = targets.${system} or null;

  buildOptionsAt = level: "--locked --offline --target ${platform.target} --build-root \"$TMPDIR/build\" -O${level}";
  buildOptions = buildOptionsAt "0";

  # The stage 1 compiler: the aihc package that the release compiles. Its
  # executable builds the stores of the other checks, and the aihc-tests
  # check runs its test suites. The level is part of the identity of an
  # installed package, so stage 1 has its own dependency store.
  stage1Package = {
    name = "aihc";
    directory = "bin/aihc";
  };
  stage1Level = "1";

  # The C libraries that the packages of the plans link: libffi for
  # aihc-testing, zlib for zlib, and curses for terminfo.
  systemLibraries = [pkgs.libffi pkgs.zlib pkgs.ncurses];

  hackageSources =
    pkgs.runCommand "aihc-test-suite-hackage-sources" {
      nativeBuildInputs = [aihc pkgs.cacert];
      outputHashMode = "recursive";
      outputHashAlgo = "sha256";
      outputHash = sourcesHashes.${system};
    } ''
      export HOME="$TMPDIR"
      export XDG_CACHE_HOME="$TMPDIR/cache"
      export SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
      export SYSTEM_CERTIFICATE_PATH=${pkgs.cacert}/etc/ssl/certs
      cp -R --no-preserve=mode ${planSource} "$TMPDIR/source"
      cd "$TMPDIR/source"
      export AIHC_CORE_LIBS_ROOT="$PWD"
      ${pkgs.lib.concatMapStrings (package: ''
          echo "Getting the Hackage sources of ${package}"
          aihc plan ${package} --locked --target ${platform.target} > /dev/null
        '')
        packages}
      # Only the release archives and the cabal files at a locked revision.
      # The version lists, the newest revisions, and the logs can change.
      mkdir -p "$out/hackage-query/cabal"
      cp -R "$XDG_CACHE_HOME/aihc/hackage" "$out/hackage"
      find "$XDG_CACHE_HOME/aihc/hackage-query/cabal" -name '*-r[0-9]*.cabal' -exec cp {} "$out/hackage-query/cabal/" \;
    '';

  buildWithRelease = name: command:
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
      mkdir -p "$XDG_CACHE_HOME/aihc"
      cp -R --no-preserve=mode ${hackageSources}/. "$XDG_CACHE_HOME/aihc/"
      # The C libraries of the packages.
      export CPATH="${pkgs.lib.makeSearchPathOutput "dev" "include" systemLibraries}''${CPATH:+:$CPATH}"
      export LIBRARY_PATH="${pkgs.lib.makeLibraryPath systemLibraries}''${LIBRARY_PATH:+:$LIBRARY_PATH}"
      # Use the core libraries that the released compiler includes.
      unset AIHC_CORE_LIBS_ROOT
      ${command}
    '';

  # The release accepts inline tables in its lock format.
  renderLockValue = value:
    if builtins.isAttrs value
    then "{${pkgs.lib.concatStringsSep ", " (pkgs.lib.mapAttrsToList (key: item: "${builtins.toJSON key} = ${renderLockValue item}") value)}}"
    else builtins.toJSON value;

  # Use a main module to request the external libraries from each lock.
  # The test command still validates the original lock and builds local code.
  seedDependencies = level: package: let
    lock = builtins.fromTOML (builtins.readFile "${planSource}/${package.directory}/aihc.lock");
    entries = builtins.filter (entry: entry.source != "local") lock.platforms.${platform.lockPlatform};
    dependencyLock = pkgs.writeText "${package.name}-dependencies.lock" ''
      format = ${toString lock.format}
      compiler = ${builtins.toJSON lock.compiler}
      [platforms]
      ${platform.lockPlatform} = [
      ${pkgs.lib.concatMapStringsSep "\n" (entry: "  ${renderLockValue entry},") entries}
      ]
    '';
    flags = pkgs.lib.concatMap (entry: ["--package" entry.name]) entries;
  in ''
    echo "Install dependencies of ${package.name}"
    cat ${dependencyLock} > aihc.lock
    time timeout 1800 aihc build Main.hs --only-dependencies ${buildOptionsAt level} --store "$out" \
      ${pkgs.lib.escapeShellArgs flags}
  '';

  dependencyStore = buildWithRelease "aihc-test-suite-dependencies" ''
    mkdir -p "$out" "$TMPDIR/dependencies"
    cd "$TMPDIR/dependencies"
    touch Main.hs
    ${pkgs.lib.concatMapStrings (seedDependencies "0") testedPackages}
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
    buildWithRelease "aihc-test-suite-${package.name}" ''
      cp -R --no-preserve=mode ${testSource (testDirectories package)} "$TMPDIR/source"
      cp -R --no-preserve=mode ${dependencyStore} "$TMPDIR/store"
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

  stage1Dependencies = buildWithRelease "aihc-stage1-dependencies" ''
    mkdir -p "$out" "$TMPDIR/dependencies"
    cd "$TMPDIR/dependencies"
    touch Main.hs
    ${seedDependencies stage1Level stage1Package}
  '';

  # Stage 1 has two derivations, and Nix builds them at the same time. The
  # stores need only the executable, so they do not wait for the test
  # suites. Each derivation compiles the library of aihc once.
  stage1Directories = pkgs.lib.unique ([stage1Package.directory] ++ localDirectories stage1Package);
  stage1Options = "${buildOptionsAt stage1Level} --store \"$TMPDIR/store\"";
  stage1Setup = ''
    cp -R --no-preserve=mode ${testSource stage1Directories} "$TMPDIR/source"
    cp -R --no-preserve=mode ${stage1Dependencies} "$TMPDIR/store"
    cd "$TMPDIR/source"
    export aihc_datadir="$PWD/bin/aihc"
  '';

  # The output has bin/aihc and the data files of the package in
  # share/aihc. The compiler finds the data files through aihc_datadir,
  # because its built-in data directory is a path that does not exist.
  stage1 = buildWithRelease "aihc-stage1" ''
    ${stage1Setup}
    echo "Building the aihc executable"
    time aihc build exe:aihc ${stage1Options} -o "$TMPDIR/bin"
    mkdir -p "$out/libexec" "$out/bin" "$out/share/aihc/compiler/wasm"
    install -m755 "$TMPDIR/bin/aihc" "$out/libexec/aihc"
    cp -R bin/aihc/compiler/wasm/runtime "$out/share/aihc/compiler/wasm/runtime"
    cat > "$out/bin/aihc" <<EOF
    #!${pkgs.runtimeShell}
    export aihc_datadir="\''${aihc_datadir:-$out/share/aihc}"
    exec "$out/libexec/aihc" "\$@"
    EOF
    chmod +x "$out/bin/aihc"
    "$out/bin/aihc" --help > /dev/null
  '';

  # The output has the test suite executables in test-bin.
  stage1Tests = buildWithRelease "aihc-stage1-tests" ''
    ${stage1Setup}
    # The release has no build-only mode for aihc test. Thus aihc test
    # builds each test suite and then runs it with a pattern that selects
    # no test. The spec suite reads its fixtures at start, and this source
    # has no fixtures. Thus the run can fail. The build root is new, so a
    # test binary in it comes from this build. The checks below make sure
    # that the build made each test binary.
    echo "Building the test suites of aihc"
    time aihc test aihc ${stage1Options} \
      --test-option=--pattern --test-option='$0 == "no test"' || true
    for suite in spec dev-spec; do
      test -x "$TMPDIR"/build/*/test-bin/aihc/"$suite"
    done
    mkdir -p "$out/test-bin"
    cp "$TMPDIR"/build/*/test-bin/aihc/* "$out/test-bin/"
  '';
in
  pkgs.lib.optionalAttrs (platform != null) {
    aihc-stage1 = stage1;
    aihc-stage1-tests = stage1Tests;
    aihc-test-suite-hackage-sources = hackageSources;
    aihc-test-suites = testSuites;
  }
