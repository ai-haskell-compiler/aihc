{root}: let
  matchesSuffix = pkgs: suffixes: path: let
    baseName = baseNameOf path;
  in
    builtins.any (suffix: pkgs.lib.hasSuffix suffix baseName) suffixes;

  # A directory is kept only when it leads to one of the prefixes or lies
  # under one. A filter that keeps every directory makes each new directory
  # anywhere in the repository change every source hash, and that rebuilds
  # every package.
  keepsDirectory = pkgs: prefixes: relPath: let
    directory = relPath + "/";
  in
    builtins.any (prefix: pkgs.lib.hasPrefix prefix directory || pkgs.lib.hasPrefix directory prefix) prefixes;

  mkComponentSrc = subpath: suffixes: pkgs:
    pkgs.lib.cleanSourceWith {
      src = root + subpath;
      filter = path: type: let
        baseName = baseNameOf path;
        matchesSourceSuffix = matchesSuffix pkgs suffixes path;
      in
        type == "directory" || matchesSourceSuffix || baseName == "LICENSE" || baseName == "CHANGELOG.md";
    };

  mkRootSubsetSrc = prefixes: suffixes: pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        baseName = baseNameOf path;
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        inSubset = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) prefixes;
        matchesSourceSuffix = matchesSuffix pkgs suffixes path;
      in
        if type == "directory"
        then keepsDirectory pkgs prefixes relPath
        else inSubset && (matchesSourceSuffix || baseName == "LICENSE" || baseName == "CHANGELOG.md");
    };

  exampleSourceSuffixes = [
    ".hs"
    ".hs-boot"
    ".cabal"
    "args"
    "exit"
    "exit.ghc"
    "exit.wasm32-wasip3"
    "max-peak-heap-bytes"
    "stdin"
    "stderr"
    "stdout"
    "wasm-preopen-paths"
  ];

  # The core libraries carry headers of their own: a capi import of
  # Foreign.C.Error names one, and its wrapper is compiled against it.
  # The runtime package aihc-rts is C, headers and Lir units.
  coreLibrarySourceSuffixes = exampleSourceSuffixes ++ [".c" ".h" ".lir"];

  projectPackagePrefixes = ["bin/" "components/" "tooling/" "core-libs/"];
in rec {
  # Source filtering: only include relevant files for each component.
  # This prevents rebuilds when unrelated files change.
  evalFixturesSrc = mkComponentSrc "/test/Test/Fixtures/eval" [
    ".yaml"
    ".yml"
  ];

  resolveSrc = mkComponentSrc "/components/aihc-resolve" [
    ".hs"
    ".hs-boot"
    ".cabal"
    ".yaml"
    ".yml"
  ];

  tcSrc =
    mkRootSubsetSrc [
      "components/aihc-tc/"
      # The test suites compile the core library wiring of the compiler in
      # place.
      "bin/aihc/prim-wiring/"
      "core-libs/aihc-prim/src/Aihc/Prim/IO.hs"
      "core-libs/aihc-prim/src/GHC/Classes.hs"
      "core-libs/aihc-prim/src/GHC/Prim.hs"
      "core-libs/aihc-prim/src/GHC/Prim/Base.hs"
      "core-libs/aihc-prim/src/GHC/Prim/IO.hs"
      "core-libs/aihc-prim/src/GHC/Prim/Integer.hs"
      "core-libs/aihc-prim/src/GHC/Prim/Natural.hs"
      "core-libs/aihc-prim/src/GHC/Prim/Show.hs"
      "core-libs/aihc-prim/src/GHC/Tuple.hs"
      "core-libs/aihc-prim/src/GHC/Types.hs"
    ] [
      ".hs"
      ".hs-boot"
      ".cabal"
      ".yaml"
      ".yml"
    ];

  baseSrc = mkComponentSrc "/core-libs/aihc-base" [
    ".hs"
    ".hs-boot"
    ".cabal"
    ".h"
  ];

  hackageSrc = mkComponentSrc "/tooling/aihc-hackage" [
    ".hs"
    ".hs-boot"
    ".cabal"
  ];

  hackageFetchSrc = mkComponentSrc "/tooling/aihc-hackage-fetch" [
    ".hs"
    ".hs-boot"
    ".cabal"
  ];

  httpSrc = mkComponentSrc "/tooling/aihc-http" [
    ".hs"
    ".hs-boot"
    ".cabal"
  ];

  packagePlanSrc = mkComponentSrc "/tooling/aihc-package-plan" [
    ".hs"
    ".hs-boot"
    ".cabal"
  ];

  testingSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        baseName = baseNameOf path;
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        prefixes = ["tooling/aihc-testing/"];
        inTesting = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) prefixes;
        matchesSourceSuffix = matchesSuffix pkgs [".hs" ".hs-boot" ".cabal" ".c"] path;
      in
        if type == "directory"
        then keepsDirectory pkgs prefixes relPath
        else inTesting && (matchesSourceSuffix || baseName == "LICENSE" || baseName == "CHANGELOG.md");
    };

  primSrc = mkComponentSrc "/core-libs/aihc-prim" [
    ".hs"
    ".hs-boot"
    ".cabal"
  ];

  rtsSrc = mkComponentSrc "/core-libs/aihc-rts" [
    ".cabal"
    ".c"
    ".h"
    ".lir"
  ];

  heapSrc = mkComponentSrc "/core-libs/aihc-heap" [
    ".hs"
    ".cabal"
    "UNLICENSE"
  ];

  internalSrc = mkComponentSrc "/core-libs/aihc-internal" [
    ".hs"
    ".hs-boot"
    ".cabal"
  ];

  systemCxxStdLibSrc = mkComponentSrc "/core-libs/system-cxx-std-lib" [
    ".cabal"
  ];

  templateHaskellSrc = mkComponentSrc "/core-libs/aihc-template-haskell" [
    ".c"
    ".hs"
    ".hs-boot"
    ".cabal"
    "LICENSE.filepath"
  ];

  resolveToolingCommonSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        prefixes = [
          "tooling/aihc-resolve-tooling-common/"
          "components/aihc-resolve/common/"
        ];
        inSubset = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) prefixes;
        matchesSourceSuffix = matchesSuffix pkgs [".hs" ".hs-boot" ".cabal"] path;
      in
        if type == "directory"
        then keepsDirectory pkgs prefixes relPath
        else inSubset && matchesSourceSuffix;
    };

  tcToolingCommonSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        prefixes = [
          "tooling/aihc-tc-tooling-common/"
          "components/aihc-tc/common/"
          "bin/aihc/prim-wiring/"
          "components/aihc-tc/test/"
        ];
        inSubset = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) prefixes;
        matchesSourceSuffix = matchesSuffix pkgs [".hs" ".hs-boot" ".cabal"] path;
      in
        if type == "directory"
        then keepsDirectory pkgs prefixes relPath
        else inSubset && matchesSourceSuffix;
    };

  aihcSrc =
    mkRootSubsetSrc [
      "bin/aihc/"
      "core-libs/aihc-prim/src/Aihc/Prim/IO.hs"
      "core-libs/aihc-prim/src/GHC/Classes.hs"
      "core-libs/aihc-prim/src/GHC/Prim.hs"
      "core-libs/aihc-prim/src/GHC/Tuple.hs"
      "core-libs/aihc-prim/src/GHC/Types.hs"
      # aihc-dev explore embeds the TextMate grammars.
      "editors/grammars/syntaxes/"
    ] [
      ".hs"
      ".hs-boot"
      ".tmLanguage.json"
      ".cabal"
      ".c"
      # The C++ source of the cxx-sources build fixture.
      ".cpp"
      # The Objective-C source of the cxx-sources build fixture.
      ".m"
      ".h"
      ".wit"
      # The engine driver of Aihc.Wasm.Engine.
      ".mjs"
      ".yaml"
      ".yml"
      ".fc"
      ".lir"
      # The golden assembly of the native backends.
      ".s"
      # The assembly source of the asm-sources build fixture.
      ".S"
      "expected.txt"
      # The package file that a splice of the engine-splices fixture reads.
      "table.txt"
      # The configure script and header template of the install fixture for
      # build-type Configure packages.
      "configure"
      ".h.in"
      # The .hsc sources of the code-quality install fixtures.
      ".hsc"
      # The .chs sources of the code-quality install fixtures.
      ".chs"
      # The project file of the test-suites build fixture.
      "cabal.project"
    ];

  examplesSrc = mkRootSubsetSrc ["examples/"] exampleSourceSuffixes;

  coreLibrariesSrc = mkRootSubsetSrc ["core-libs/"] coreLibrarySourceSuffixes;

  exampleSrc = exampleName:
    mkRootSubsetSrc ["examples/${exampleName}/"] exampleSourceSuffixes;

  haddockSrc = mkComponentSrc "/bin/aihc-haddock" [
    ".hs"
    ".hs-boot"
    ".cabal"
    ".json"
    ".txt"
    ".sh"
  ];

  # The helper uses the shared compiler library.
  playSrc = mkRootSubsetSrc [
    "bin/aihc-play/"
  ] [".hs" ".cabal"];

  # The guide, without the site that a local build writes.
  guideSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root + "/docs/aihc-guide";
      filter = path: _type: let
        relPath = pkgs.lib.removePrefix ((toString root) + "/docs/aihc-guide/") (toString path);
      in
        !(pkgs.lib.hasPrefix "site" relPath || pkgs.lib.hasPrefix "node_modules" relPath || pkgs.lib.hasPrefix "src/play/kit" relPath);
    };

  # The files that a plan of the project packages reads: the project file,
  # the cabal files, and the lock files. The Hackage sources of the aihc test
  # suites change only when one of these changes.
  projectPlanSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        baseName = baseNameOf path;
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        inPackages = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) projectPackagePrefixes;
        isFixture = pkgs.lib.hasInfix "/test/Test/Fixtures/" (toString path) || pkgs.lib.hasInfix "/fixtures/" (toString path);
      in
        if type == "directory"
        then !isFixture && keepsDirectory pkgs projectPackagePrefixes relPath
        else
          relPath
          == "cabal.project"
          || (inPackages && !isFixture && (pkgs.lib.hasSuffix ".cabal" baseName || baseName == "aihc.lock"));
    };

  # Include the Cabal files that cabal.project names. Include full source
  # only for the test packages and the source directory that aihc-tc shares.
  projectTestSrc = packageDirectories: pkgs: let
    testPrefixes = map (directory: directory + "/") packageDirectories ++ ["bin/aihc/prim-wiring/"];
  in
    pkgs.lib.cleanSourceWith {
      src = pkgs.lib.cleanSource root;
      filter = path: type: let
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        parts = pkgs.lib.splitString "/" relPath;
        inTests = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) testPrefixes;
        inPackages = builtins.any (prefix: pkgs.lib.hasPrefix prefix relPath) projectPackagePrefixes;
        isBuildOutput =
          builtins.any (part: builtins.elem part ["dist-newstyle" ".aihc-target" "node_modules"])
          parts;
      in
        !isBuildOutput
        && (
          if type == "directory"
          then keepsDirectory pkgs testPrefixes relPath || (builtins.length parts <= 2 && keepsDirectory pkgs projectPackagePrefixes relPath)
          else relPath == "cabal.project" || inTests || (inPackages && builtins.length parts == 3 && pkgs.lib.hasSuffix ".cabal" relPath)
        );
    };

  # Filtered source for nix linting - only nix files.
  nixSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        baseName = baseNameOf path;
      in
        type == "directory" || pkgs.lib.hasSuffix ".nix" baseName;
    };

  # Cabal formatting should not be invalidated by ordinary Haskell changes.
  cabalSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type:
        type == "directory" || pkgs.lib.hasSuffix ".cabal" (baseNameOf path);
    };

  # Filtered source for C linting/formatting, including tool configuration.
  cSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        baseName = baseNameOf path;
        relPath = pkgs.lib.removePrefix ((toString root) + "/") (toString path);
        isBuildOutput = relPath == "dist-newstyle" || pkgs.lib.hasPrefix "dist-newstyle/" relPath;
        isCSource =
          pkgs.lib.hasSuffix ".c" baseName
          || pkgs.lib.hasSuffix ".h" baseName
          || pkgs.lib.hasSuffix ".wit" baseName;
        isCConfig = baseName == ".clang-format" || baseName == ".clang-tidy";
        # A fixture's C source is a test input, and may include a header that
        # only exists once the install under test has generated it.
        isFixture = pkgs.lib.hasInfix "/test/Test/Fixtures/" (toString path);
      in
        !isBuildOutput && !isFixture && (type == "directory" || isCSource || isCConfig);
    };

  # Filtered source for scripts - only shell scripts.
  scriptsSrc = pkgs:
    pkgs.lib.cleanSourceWith {
      src = root;
      filter = path: type: let
        baseName = baseNameOf path;
      in
        type == "directory" || (pkgs.lib.hasSuffix ".sh" baseName && pkgs.lib.hasInfix "/scripts" (toString path));
    };
}
