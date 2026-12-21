# The system C libraries that Stackage packages need. Without them, the
# packages fail to build with a missing C header or a failed configure
# script.
#
# The list has each library that a package of LTS 25 gives in its
# pkgconfig-depends or extra-libraries fields. The nixpkgs Haskell package
# set gives the Nix package of each library. For a package that is not in
# the nixpkgs Haskell package set, the list comes from its cabal file.
#
# The list does not include these libraries:
#
# - windows.h for Win32 and windns. These packages do not build on a Linux
#   or macOS host.
# - CUDA for cuda. Its license is not free.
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
    # X11, Xauth, X11-xft, place-cursor-at, gi-xlib.
    libx11
    libxext
    libxrandr
    libxinerama
    libxscrnsaver
    libxrender
    libxau
    libxft
    # bindings-GLFW compiles its own copy of GLFW.
    libGL
    libGLU
    libxi
    libxcursor
    libxxf86vm
    # pcre-light, regex-pcre.
    pcre
    # regex-pcre2.
    pcre2
    # sdl2, sdl2-gfx, sdl2-image, sdl2-mixer, sdl2-ttf.
    SDL2
    SDL2_gfx
    SDL2_image
    SDL2_mixer
    SDL2_ttf
    # OpenAL, ALUT.
    openal
    freealut
    # text-icu, ppad-bip39.
    icu
    # alsa-core, alsa-seq, alsa-mixer, alsa-pcm, PortMidi.
    alsa-lib
    # hmatrix-gsl, hmatrix-gsl-stats, hmatrix-special, hsignal.
    gsl
    # hmatrix, hmatrix-morpheus, blas-ffi, blas-hs, lapack-ffi, hsignal.
    openblas
    blas
    lapack
    # mpi-hs.
    mpi
    # rocksdb-haskell, rocksdb-haskell-jprupp.
    rocksdb
    # zeromq4-haskell.
    zeromq
    # c14n.
    libxml2
    # hexpat, gd.
    expat
    # fft, fftw-ffi, vector-fftw.
    fftw
    fftwFloat
    # flac.
    flac
    # gd.
    gd
    fontconfig
    freetype
    libjpeg
    libpng
    # zlib, digest, adler32, gd, keter-rate-limiting-plugin.
    zlib
    # bzlib, bzlib-conduit.
    bzip2
    # lzma.
    xz
    # brotli.
    brotli
    # glpk-headers, comfort-glpk.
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
    # curl.
    curl
    # discount.
    discount
    # freenect.
    freenect
    # hidapi.
    udev
    # taffybar.
    systemd
    # hmpfr.
    mpfr
    # chemical-equation.
    flint
    # primecount.
    primecount
    # srtree.
    nlopt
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
    # libsodium-bindings, netcode-io, saltine.
    libsodium
    # secp256k1-haskell.
    secp256k1
    # lmdb.
    lmdb
    # lua with the flag system-lua. The package gives the Lua 5.4 API.
    lua5_4
    # magic.
    file
    # Imlib.
    imlib2
    # htaglib.
    taglib
    # xxhash-ffi.
    xxhash
    # persistent-sqlite, simplest-sqlite.
    sqlite
    # HsOpenSSL, happstack-server-tls, hlibgit2, hopenssl.
    openssl
    # libtorch-ffi.
    libtorch-bin
    # haskell-gi, haskell-gi-base, and the gi-* packages.
    glib
    gobject-introspection
    # simple-cairo, simple-pango, gi-cairo, gi-pango, gi-pangocairo.
    cairo
    pango
    # gi-atk.
    at-spi2-core
    # gi-freetype2, gi-harfbuzz.
    harfbuzz
    # gi-gdkpixbuf.
    gdk-pixbuf
    # gi-graphene.
    graphene
    # gi-gtk3, gi-gdk3, gi-gdkx113, gtk-sni-tray, taffybar, dbus-menu,
    # moffy-samples-gtk3-run.
    gtk3
    # gi-gtk4, gi-gdk4, gi-gdkx114, gi-gsk, moffy-samples-gtk4-run.
    gtk4
    # gi-gtk-layer-shell.
    gtk-layer-shell
    # gi-gtksource5.
    gtksourceview5
    # gi-dbusmenu, gi-dbusmenugtk3.
    libdbusmenu
    libdbusmenu-gtk3
    # gi-soup3.
    libsoup_3
    # gi-vte.
    vte
    # gi-javascriptcore6.
    webkitgtk_6_0
    # gi-wireplumber.
    wireplumber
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
  ];
  # Some libraries, for example alsa-lib and udev, exist only on Linux.
  # Nixpkgs marks some libraries as broken on a platform, for example
  # webkitgtk on macOS.
  usable = library:
    pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform library
    && !(library.meta.broken or false);
in
  pkgs.lib.filter usable libraries
