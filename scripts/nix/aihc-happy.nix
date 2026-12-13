# happy, the parser generator, built from its Hackage release by the
# released aihc. GHC does not build it.
#
# happy/aihc.lock gives the plan. To plan it again, unpack the release,
# copy the lock into it, and run `aihc build . --executable happy --update`
# there. Then copy the lock back, and change `version` and `sha256` here.
#
# happy reads its parser templates from the data files of happy-lib. The
# executable is a wrapper that gives the data directory in happy_lib_datadir.
{
  pkgs,
  # The released aihc that builds happy.
  aihc,
}: let
  inherit (pkgs) lib;
  version = "2.2";
  # The SHA-256 digest of the release archive of happy.
  sha256 = "2e9345c99a61bc29b5a1b9d5c1ea791cbea219499a4c01ed71f33c3af34a5eb0";
  lockFile = ./happy/aihc.lock;

  # The build of happy needs no Haskell build tool. A tool from nixpkgs would
  # make GHC a build input.
  lockPackages = import ./aihc-lock.nix {
    inherit pkgs aihc;
    buildFlags = ["-O1"];
    happy = null;
    alex = null;
    hsc2hs = null;
  };

  lock = builtins.fromTOML (builtins.readFile lockFile);
  entries = lock.platforms.${lockPackages.platform.lockPlatform};
  happyLib = lib.findFirst (entry: entry.name == "happy-lib") (throw "aihc-happy: the lock has no happy-lib") entries;

  hackageArchive = name: version: sha256:
    (import ./fetch-hackage.nix {inherit pkgs;}).file {
      url = "https://hackage.haskell.org/package/${name}-${version}/${name}-${version}.tar.gz";
      inherit sha256;
    };

  # The release of happy with the lock.
  src = pkgs.runCommand "happy-${version}-source" {} ''
    mkdir -p "$out"
    tar -xzf ${hackageArchive "happy" version sha256} -C "$out" --strip-components=1
    cp ${lockFile} "$out/aihc.lock"
  '';

  executable = lockPackages.buildPackage {
    name = "happy-${version}-executable";
    inherit src lockFile;
    input = ".";
    executables = ["happy"];
    oneDependencyBuild = true;
  };

  # A small grammar. The build of the package runs happy on it, so a
  # wrapper that does not find the templates stops the build.
  grammar = pkgs.writeText "Check.y" ''
    {
    module Main where
    }
    %name parse
    %tokentype { Char }
    %token 'a' { 'a' }
    %%
    S : 'a' S { 1 + $2 }
      |       { 0 :: Int }
    {
    happyError :: [Char] -> a
    happyError _ = error "parse error"
    main :: IO ()
    main = print (parse "aaa")
    }
  '';
in
  pkgs.runCommand "happy-${version}" {
    nativeBuildInputs = [pkgs.makeWrapper];
    meta.mainProgram = "happy";
  } ''
    mkdir -p "$out/share/happy-lib"
    tar -xzf ${hackageArchive "happy-lib" happyLib.version happyLib.sha256} -C "$TMPDIR"
    cp "$TMPDIR/happy-lib-${happyLib.version}/data/"* "$out/share/happy-lib/"
    makeWrapper ${executable}/bin/happy "$out/bin/happy" \
      --set happy_lib_datadir "$out/share/happy-lib"
    "$out/bin/happy" --ghc ${grammar} -o "$TMPDIR/Check.hs"
    grep -q 'parse' "$TMPDIR/Check.hs"
  ''
