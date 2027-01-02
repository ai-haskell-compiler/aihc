# Build the packages of an aihc.lock file with aihc, one derivation for
# each package, and build local packages on top of them.
#
# The lock gives each fact that Nix needs, so the evaluation reads no
# other file and runs no build:
#
# * The `sha256` and `cabal-sha256` keys of a Hackage entry give the fixed
#   hashes of its release archive and of its cabal file at the locked
#   revision.
# * The `depends` key of an entry gives the packages that it depends on.
#
# One derivation builds aihc-base and its dependencies, because each build
# of a main module needs them. Each other core or Hackage package has its
# own derivation. Its output is the one store entry of the package. The
# derivation makes a store from links to the entries of its dependencies,
# and aihc builds only the package itself. Thus a change to the lock builds
# only the packages that changed and the packages that depend on them.
{
  pkgs,
  # The aihc executable. Its compiler identity is a part of each store
  # entry name.
  aihc,
  # The C libraries that the packages link, as libffi or zlib.
  systemLibraries ? [],
  # The aihc options for each build, as the optimization level.
  buildFlags ? ["-O0"],
  # The aihc options for the build of the local packages only, as the
  # warning options. The builds of the dependencies do not get them. Thus a
  # change of these options does not build the dependencies again.
  localBuildFlags ? [],
  # More tools for each build, as the wasm tools of Template Haskell splices.
  extraInputs ? [],
  # More shell commands that set the environment of each build. Each line
  # ends with a newline.
  extraEnvironment ? "",
  # The Haskell build tools of each build. Some Hackage packages have Happy
  # or Alex sources, as the grammar of pretty-show, or hsc2hs sources. A
  # null value removes the tool.
  happy ? pkgs.haskellPackages.happy,
  alex ? pkgs.haskellPackages.alex,
  hsc2hs ? pkgs.haskellPackages.hsc2hs,
}: let
  inherit (pkgs) lib;

  # The aihc target and the lock platform key of each system.
  platforms = {
    aarch64-darwin = {
      target = "apple-arm64";
      lockPlatform = "osx-aarch64";
    };
    aarch64-linux = {
      target = "linux-arm64";
      lockPlatform = "linux-aarch64";
    };
    x86_64-linux = {
      target = "linux-amd64";
      lockPlatform = "linux-x86_64";
    };
  };
  platform = platforms.${pkgs.stdenv.hostPlatform.system} or (throw "aihc-lock: no aihc target for ${pkgs.stdenv.hostPlatform.system}");

  release = entry: "${entry.name}-${entry.version}";
  hackageUrl = entry: "https://hackage.haskell.org/package/${release entry}";

  # The unpacked release archive, as the download cache of aihc keeps it.
  # The marker holds the digest of the archive.
  hackageSource = entry:
    pkgs.runCommand "hackage-${release entry}" {
      src = pkgs.fetchurl {
        url = "${hackageUrl entry}/${release entry}.tar.gz";
        sha256 = entry.sha256 or (throw "aihc-lock: ${release entry} has no sha256 key; plan the lock again");
      };
    } ''
      mkdir -p "$out"
      tar -xzf "$src" -C "$out" --strip-components=1
      printf '%s' ${entry.sha256} > "$out/.complete"
    '';

  # The cabal file at the locked revision.
  hackageCabalFile = entry:
    pkgs.fetchurl {
      name = "${release entry}-r${toString entry.revision}.cabal";
      url = "${hackageUrl entry}/revision/${toString entry.revision}.cabal";
      # A reset of an HTTP/2 stream stops the download, because the retries of
      # fetchurl continue a file and Hackage does not support that. HTTP/1.1
      # does not have such resets.
      curlOptsList = ["--http1.1"];
      sha256 = entry.cabal-sha256 or (throw "aihc-lock: ${release entry} has no cabal-sha256 key; plan the lock again");
    };

  # The name of a package in the file name of a cabal file in the aihc
  # cache. It stays distinct when the file system ignores case. An uppercase
  # letter is an underscore and the lowercase letter, and an underscore is
  # two underscores. See caseDistinctComponent in Aihc.Hackage.Query.
  caseDistinctComponent =
    builtins.replaceStrings (["_"] ++ lib.upperChars) (["__"] ++ map (letter: "_" + letter) lib.lowerChars);

  # Shell commands that put the Hackage entries into the aihc cache at
  # "$XDG_CACHE_HOME/aihc". A locked plan reads only these files. The plan
  # writes generated files into the source of each package, also of a
  # package that is in the store, so each source is a writable copy.
  cacheCommands = entries: let
    hackage = builtins.filter (entry: entry.source == "hackage") entries;
  in ''
    mkdir -p "$XDG_CACHE_HOME/aihc/hackage" "$XDG_CACHE_HOME/aihc/hackage-query/cabal"
    ${lib.concatMapStrings (entry: ''
        cp -R --no-preserve=mode ${hackageSource entry} "$XDG_CACHE_HOME/aihc/hackage/${release entry}"
        ln -s ${hackageCabalFile entry} "$XDG_CACHE_HOME/aihc/hackage-query/cabal/${caseDistinctComponent entry.name}-${entry.version}-r${toString entry.revision}.cabal"
      '')
      hackage}
  '';

  # A lock value in TOML. A list is valid TOML in its JSON form.
  renderValue = value:
    if builtins.isAttrs value
    then "{${lib.concatStringsSep ", " (lib.mapAttrsToList (key: item: "${builtins.toJSON key} = ${renderValue item}") value)}}"
    else builtins.toJSON value;

  renderLock = lock: entries: ''
    format = ${toString lock.format}
    compiler = ${builtins.toJSON lock.compiler}
    [platforms]
    ${platform.lockPlatform} = [
    ${lib.concatMapStrings (entry: "  ${renderValue entry},\n") entries}]
  '';

  # Shell commands that add links to the entries of each store to the store
  # at "$TMPDIR/store".
  linkCommands = stores: ''
    mkdir -p "$TMPDIR/store"
    for store in ${lib.concatStringsSep " " stores}; do
      for directory in "$store"/*; do
        mkdir -p "$TMPDIR/store/$(basename "$directory")"
        for entry in "$directory"/*; do
          ln -s "$entry" "$TMPDIR/store/$(basename "$directory")/$(basename "$entry")"
        done
      done
    done
  '';

  hsc2hsSetup = lib.optionalString (hsc2hs != null) "export AIHC_HSC2HS=${hsc2hs}/bin/hsc2hs";

  # A derivation that runs a script with aihc and the tools that its builds
  # need. The script starts with the environment of aihc.
  runAihc = name: script:
    pkgs.runCommandCC name {
      # aihc compiles C with clang and archives with the LLVM tools.
      nativeBuildInputs =
        [
          aihc
          pkgs.coreutils
          pkgs.llvmPackages.bintools
          pkgs.llvmPackages.clang
        ]
        ++ lib.optional (happy != null) happy
        ++ lib.optional (alex != null) alex
        ++ extraInputs;
      buildInputs = systemLibraries;
    } ''
      export LANG=C.UTF-8
      export LC_ALL=C.UTF-8
      ${hsc2hsSetup}
      export HOME="$TMPDIR"
      export XDG_CACHE_HOME="$TMPDIR/cache"
      # Print plain progress lines, not a live display.
      export TERM=dumb
      # Use the core libraries that the compiler includes.
      unset AIHC_CORE_LIBS_ROOT
      export CPATH="${lib.makeSearchPathOutput "dev" "include" systemLibraries}''${CPATH:+:$CPATH}"
      export LIBRARY_PATH="${lib.makeLibraryPath systemLibraries}''${LIBRARY_PATH:+:$LIBRARY_PATH}"
      ${extraEnvironment}${script}'';

  # Build the packages of the entries into a store that has the entries of
  # the given stores. The output has only the new entries.
  #
  # A main module with no imports requests the packages. Each entry is a
  # goal, so the plan agrees with the lock. The entries and the stores are
  # sorted, so that two locks with the same packages give one derivation.
  buildEntries = name: lock: unsortedEntries: unsortedStores: let
    entries = lib.sort (a: b: a.name < b.name) unsortedEntries;
    stores = lib.sort (a: b: a < b) (map toString unsortedStores);
  in
    runAihc name ''
      ${cacheCommands entries}
      ${linkCommands stores}
      mkdir "$TMPDIR/main"
      cd "$TMPDIR/main"
      touch Main.hs
      cp ${pkgs.writeText "${name}.lock" (renderLock lock entries)} aihc.lock
      aihc build Main.hs --only-dependencies --locked --offline \
        --target ${platform.target} --store "$TMPDIR/store" --build-root "$TMPDIR/build" \
        ${lib.escapeShellArgs (buildFlags ++ lib.concatMap (entry: ["--package" entry.name]) entries)}
      # Keep only the entries that this build made. The links are the
      # entries of the dependencies.
      cd "$TMPDIR/store"
      for directory in *; do
        for entry in "$directory"/*; do
          if [ ! -L "$entry" ] && [ -d "$entry" ]; then
            mkdir -p "$out/$directory"
            mv "$entry" "$out/$directory/"
          fi
        done
      done
      if [ ! -d "$out" ]; then
        echo "aihc-lock: the build of ${name} made no store entry" >&2
        exit 1
      fi
    '';

  # The packages of one lock.
  #
  # The result has `packages`, with one store derivation for each core and
  # Hackage entry, and `store`, which has the entries of all of them. The
  # local entries are not in the result.
  forLock = lockFile: let
    lock = builtins.fromTOML (builtins.readFile lockFile);
    entries = lock.platforms.${platform.lockPlatform} or (throw "aihc-lock: ${toString lockFile} has no plan for ${platform.lockPlatform}");
    byName = builtins.listToAttrs (map (entry: {
        inherit (entry) name;
        value = entry;
      })
      entries);
    built = builtins.filter (entry: entry.source != "local") entries;

    dependsOf = entry: entry.depends or (throw "aihc-lock: ${entry.name} has no depends key; plan the lock again");
    # The transitive dependencies of each entry. The attribute set is lazy,
    # so each closure is computed one time.
    closures = builtins.mapAttrs (_: entry: lib.unique (lib.concatMap (dependency: [dependency] ++ closures.${dependency}) (dependsOf entry))) byName;

    # A main module always needs aihc-base, so aihc-base and its
    # dependencies are in each build. One derivation builds them.
    baseNames = ["aihc-base"] ++ closures.aihc-base;
    baseEntries = builtins.filter (entry: builtins.elem entry.name baseNames) built;
    base = buildEntries "aihc-base-libraries" lock baseEntries [];

    # Each other package has its own derivation.
    package = entry: let
      dependencies = builtins.filter (dependency: !(builtins.elem dependency baseNames)) closures.${entry.name};
    in
      buildEntries "aihc-${release entry}" lock (baseEntries ++ map (dependency: byName.${dependency}) dependencies ++ [entry]) ([base] ++ map (dependency: packages.${dependency}) dependencies);

    packages = builtins.listToAttrs (map (entry: {
        inherit (entry) name;
        value =
          if builtins.elem entry.name baseNames
          then base
          else package entry;
      })
      built);
  in {
    inherit packages;
    # One store with the entries of each core and Hackage package, as links.
    store = pkgs.runCommand "aihc-store" {} ''
      ${linkCommands (lib.unique (builtins.attrValues packages))}
      mv "$TMPDIR/store" "$out"
    '';
    # One derivation that builds each core and Hackage package of the lock.
    # One aihc process builds the packages in parallel, so this derivation
    # is faster than `packages` when nothing is in the Nix store yet. A
    # change to the lock builds all of them again.
    dependencies = buildEntries "aihc-lock-dependencies" lock built [];
    # Shell commands that put the Hackage releases of the lock into the
    # aihc cache at "$XDG_CACHE_HOME/aihc".
    cache = cacheCommands entries;
  };

  # Build the executables of a local package with the plan of its lock.
  #
  # `src` has the package, the local packages of its lock, and the project
  # file, if it has one. aihc runs in `src` with `input` as its input, as a
  # package directory or a project target. The core and Hackage packages
  # come from the derivations of `forLock`. Thus a change to the local
  # sources builds only the local packages. The output has the executables
  # in "$out/bin".
  buildPackage = {
    name,
    src,
    input,
    lockFile,
    # The executables to build. An empty list builds each executable.
    executables ? [],
    # Build the core and Hackage packages in one derivation, with
    # `dependencies` of `forLock`, and not one derivation for each package.
    oneDependencyBuild ? false,
  }: let
    locked = forLock lockFile;
    storeCommands =
      if oneDependencyBuild
      then linkCommands [locked.dependencies]
      else "cp -R --no-preserve=mode ${locked.store} \"$TMPDIR/store\"";
  in
    runAihc name ''
      ${locked.cache}
      # The entries of the dependencies are links. The build writes the
      # entries of the local packages beside them.
      ${storeCommands}
      cp -R --no-preserve=mode ${src} "$TMPDIR/source"
      cd "$TMPDIR/source"
      aihc build ${lib.escapeShellArg input} --locked --offline \
        --target ${platform.target} --store "$TMPDIR/store" --build-root "$TMPDIR/build" \
        --output "$out/bin" \
        ${lib.escapeShellArgs (buildFlags ++ localBuildFlags ++ lib.concatMap (executable: ["--executable" executable]) executables)}
    '';
in {
  inherit platform runAihc forLock buildPackage;
}
