# The precompiled aihc executable of a GitHub release. This file is the one
# place that gives the version of the released aihc. The flake gives it to
# the other Nix files as mkAihcRelease.
#
# The release has executables for two systems only. For each other system,
# the value is null.
#
# To use a new release, change `version` and each `hash`. The hashes come
# from the SHA256SUMS file of the release. Convert each one with
# `nix hash convert --hash-algo sha256 --to sri HASH`.
#
# The file aihc-VERSION-TARGET.gz of a release is the executable, compressed
# with gzip. It is not a tar archive.
pkgs: let
  version = "0.3.5";
  assets = {
    aarch64-darwin = {
      target = "apple-arm64";
      hash = "sha256-1yItpMbCtPcPt9sSpfVuUL0HZSrMGnQsaKCOuiofWUc=";
    };
    x86_64-linux = {
      target = "linux-amd64";
      hash = "sha256-rANG1h1dfhN8OMt9UhVLgfjc7/W4SPuEQ+CkfHZ8HoA=";
    };
  };
  asset = assets.${pkgs.stdenv.hostPlatform.system} or null;
  name = "aihc-${version}-${asset.target}";
in
  if asset == null
  then null
  else
    pkgs.stdenvNoCC.mkDerivation {
      pname = "aihc-release";
      inherit version;
      src = pkgs.fetchurl {
        url = "https://github.com/ai-haskell-compiler/aihc/releases/download/v${version}/${name}.gz";
        inherit (asset) hash;
      };
      # The Linux executable is static, and the macOS executable links only
      # system libraries. Thus the executable needs no change.
      dontUnpack = true;
      dontConfigure = true;
      dontBuild = true;
      dontFixup = true;
      installPhase = ''
        runHook preInstall
        mkdir -p "$out/bin"
        gzip -dc "$src" > "$out/bin/aihc"
        chmod 755 "$out/bin/aihc"
        runHook postInstall
      '';
      doInstallCheck = true;
      installCheckPhase = ''
        "$out/bin/aihc" --help > /dev/null
      '';
      meta = {
        description = "Precompiled aihc ${version} from the GitHub release";
        homepage = "https://github.com/ai-haskell-compiler/aihc";
        license = pkgs.lib.licenses.unlicense;
        platforms = builtins.attrNames assets;
        mainProgram = "aihc";
      };
    }
