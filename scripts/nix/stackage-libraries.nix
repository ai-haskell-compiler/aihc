# The system C libraries that Stackage packages need. Without them, the
# packages fail to build with a missing C header or a failed configure
# script. The list comes from the Stackage nightly run of issue #4305.
#
# The list does not include Windows-only packages such as Win32 and windns.
# They need windows.h, and they do not build on a Linux or macOS host.
pkgs: let
  # hruby asks pkg-config for the module "ruby". Nixpkgs gives the module
  # only with its version in the name, for example "ruby-3.4".
  rubyPkgConfig = pkgs.runCommand "ruby-pkg-config" {} ''
    mkdir -p $out/lib/pkgconfig
    cp ${pkgs.ruby}/lib/pkgconfig/ruby-*.pc $out/lib/pkgconfig/ruby.pc
  '';
  libraries = with pkgs; [
    # postgresql-libpq-configure, hpqtypes, and the packages that use them.
    libpq
    # X11.
    libx11
    libxext
    libxrandr
    libxinerama
    libxscrnsaver
    libxrender
    # bindings-GLFW compiles its own copy of GLFW.
    libGL
    libGLU
    libxi
    libxcursor
    libxxf86vm
    # pcre-light, regex-pcre.
    pcre
    # sdl2.
    SDL2
    # text-icu, ppad-bip39.
    icu
    # alsa-seq, alsa-mixer, alsa-pcm.
    alsa-lib
    # hmatrix-gsl, hmatrix-gsl-stats, hmatrix-special.
    gsl
    # hmatrix, hmatrix-morpheus.
    openblas
    lapack
    # mpi-hs.
    mpi
    # rocksdb-haskell, rocksdb-haskell-jprupp.
    rocksdb
    # zeromq4-haskell.
    zeromq
    # c14n.
    libxml2
    # fft, fftw-ffi, vector-fftw.
    fftw
    fftwFloat
    # flac.
    flac
    # gd.
    gd
    # glpk-headers.
    glpk
    # hsndfile.
    libsndfile
    # hw-kafka-client.
    rdkafka
    # jack.
    libjack2
    # nettle.
    nettle
    # pulse-simple.
    libpulseaudio
    # HDBC-odbc, odbc.
    unixodbc
    # PortMidi.
    portmidi
    # bindings-libzip.
    libzip
    # coinor-clp.
    clp
    # discount.
    discount
    # freenect.
    freenect
    # hidapi.
    udev
    # hmpfr.
    mpfr
    # hruby.
    ruby
    rubyPkgConfig
    # hs-GeoIP.
    geoip
    # hsdns.
    adns
    # inline-r.
    R
    # lame.
    lame
    # leveldb-haskell.
    leveldb
    # libsodium-bindings, netcode-io.
    libsodium
    # lmdb.
    lmdb
    # magic.
    file
    # simple-pango, moffy-samples-gtk3-run, moffy-samples-gtk4-run.
    pango
    cairo
    glib
    gtk3
    gtk4
    # nfc.
    libnfc
    # re2.
    re2
    # snappy.
    snappy
    # soxlib.
    sox
    # tasty-papi.
    papi
    # uhd.
    uhd
    # webp.
    libwebp
    # hopenssl.
    openssl
  ];
in
  # Some libraries, for example alsa-lib and udev, exist only on Linux.
  pkgs.lib.filter (pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform) libraries
