# The precompiled aihc executable of a GitHub release.
#
# The release has executables for the systems in `assets` only. For each
# other system, the value is null.
#
# To use a new release, change `version` and each `hash`. The hashes come
# from the SHA256SUMS file of the release. Convert each one with
# `nix hash convert --hash-algo sha256 --to sri HASH`.
#
# The file aihc-VERSION-TARGET.gz of a release is the executable, compressed
# with gzip. It is not a tar archive.
pkgs: let
  version = "1.5.0";
  assets = {
    aarch64-darwin = {
      target = "apple-arm64";
      hash = "sha256-Tno2nlYbx1Ru4GKHh7ZaeHqpBVZD+PySmPSN4hceEZM=";
    };
    aarch64-linux = {
      target = "linux-arm64";
      hash = "sha256-vk3DDU+qfDcnEGe4g2uGjeJ3r7MuzOr74+qmQHM/N2A=";
    };
    x86_64-linux = {
      target = "linux-amd64";
      hash = "sha256-B2ZanoXLFyezDCnk0d5W4/lWZIdP3/NTIBk88opk7fk=";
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
      # The Linux executables are static, and the macOS executable links only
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
