{
  lib,
  stdenv,
  stdenvNoCC,
  ladybird,
  fetchFromGitHub,
  fetchurl,
  rustPlatform,
  cacert,
  icu78,
  pdfjs,
  zstd,
}:
let
  # Header-only math functions from LLVM libc, matching
  # Meta/CMake/vcpkg/overlay-ports/llvm-libc/portfile.cmake.
  llvmLibcRev = "e54169423e7ee5d8b41c2f1b6f7a59000c901ee0";
  llvm-libc-headers = stdenvNoCC.mkDerivation {
    pname = "llvm-libc-headers";
    version = "0-unstable-${builtins.substring 0 8 llvmLibcRev}";

    src = fetchurl {
      url = "https://github.com/llvm/llvm-project/archive/${llvmLibcRev}.tar.gz";
      hash = "sha512-Srfx8sSaZhFIs4QUwW02AEZ/Q6KVqwODNYCY6yQ03Qwh6iAtolvNRm07jxs5dSfdd5P0pwJfeTiEkv7ikZR77Q==";
    };

    unpackPhase = ''
      runHook preUnpack
      tar xzf "$src" "llvm-project-${llvmLibcRev}/libc"
      sourceRoot="llvm-project-${llvmLibcRev}/libc"
      runHook postUnpack
    '';

    dontConfigure = true;
    dontBuild = true;

    installPhase = ''
      runHook preInstall
      for dir in hdr include shared src/__support src/string/memory_utils; do
        find "$dir" -name '*.h' -print0 | while IFS= read -r -d "" f; do
          install -Dm644 "$f" "$out/include/llvm-libc/$f"
        done
      done
      runHook postInstall
    '';
  };
in
ladybird.overrideAttrs (
  finalAttrs: prev: {
    pname = "ladybird-emacs";
    version = "0-unstable-2026-12-17";

    src = fetchFromGitHub {
      owner = "dakra";
      repo = "ladybird";
      rev = "af1810352e23b1b6dd7452f85d853257df3d0209";
      hash = "sha256-ksr6D82tPLylSb2sJ4OTGCkDRAq8SxX6n6qXdKvRRFI=";
    };

    cargoDeps = rustPlatform.fetchCargoVendor {
      inherit (finalAttrs) pname version src;
      hash = "sha256-pxTDy/9Sx0G3eEsWhRXe0k1ZDd0+wpD3b6f8ViuH+tw=";
    };

    patches = lib.optionals stdenv.hostPlatform.isDarwin [
      ./darwin-build.patch
    ];

    buildInputs = (prev.buildInputs or [ ]) ++ [
      zstd
      llvm-libc-headers
    ];

    postPatch = ''
        sed -i '/iconutil/d' UI/CMakeLists.txt
        substituteInPlace UI/cmake/InstallRules.cmake \
          --replace-fail 'install(FILES "''${LADYBIRD_BUNDLE_DIR}/Contents/Resources/app_icon.icns"' \
                         'install(FILES "''${LADYBIRD_BUNDLE_DIR}/Contents/Resources/app_icon.icns" OPTIONAL'

        # New Rust releases can deprecate APIs used by this snapshot.
        substituteInPlace Meta/CMake/rust_crate.cmake \
          --replace-fail 'set(RUSTC_TARGET_FLAGS -Dwarnings ' 'set(RUSTC_TARGET_FLAGS '

        # Upstream suffixes its reduced FFmpeg build to coexist with system FFmpeg.
        # Use nixpkgs' FFmpeg, which already provides the additional decoders.
        substituteInPlace Meta/CMake/check_for_dependencies.cmake \
          --replace-fail libavcodec-ladybird libavcodec \
          --replace-fail libavutil-ladybird libavutil \
          --replace-fail libswresample-ladybird libswresample \
          --replace-fail 'find_package(zstd CONFIG REQUIRED)' 'if (NOT TARGET zstd::libzstd_shared AND NOT TARGET zstd::libzstd_static)
          find_package(zstd CONFIG REQUIRED)
      endif()'

        perl -0pi -e \
          's/find_package\(ICU 78\.[0-9]+ EXACT REQUIRED COMPONENTS data i18n uc\)/find_package(ICU ${icu78.version} EXACT REQUIRED COMPONENTS data i18n uc)/ or die "ICU dependency not found\n"' \
          Meta/CMake/check_for_dependencies.cmake

        # Install the same PDF viewer assets and integration patch as the vcpkg build.
        cp -r ${pdfjs}/share/pdf.js pdfjs
        chmod -R u+w pdfjs
        patch -d pdfjs -p1 < Meta/CMake/vcpkg/overlay-ports/pdfjs/0001-ladybird-embed.patch

        # Don't set absolute paths in RPATH
        substituteInPlace Meta/CMake/lagom_install_options.cmake \
          --replace-fail "\''${CMAKE_INSTALL_BINDIR}" "bin" \
          --replace-fail "\''${CMAKE_INSTALL_LIBDIR}" "lib"
    ''
    + lib.optionalString stdenv.hostPlatform.isDarwin ''
      substituteInPlace Services/RequestServer/main.cpp \
        --replace-fail '@NIX_CA_BUNDLE@' '${cacert}/etc/ssl/certs/ca-bundle.crt'
    '';

    cmakeFlags = (prev.cmakeFlags or [ ]) ++ [
      (lib.cmakeBool "LADYBIRD_ENABLE_SPARKLE" false)
    ];

    preConfigure = (prev.preConfigure or "") + ''
      cmakeFlagsArray+=("-DPDFJS_DIR=$PWD/pdfjs")
    '';

    postInstall = lib.optionalString stdenv.hostPlatform.isDarwin ''
      mkdir -p $out/Applications $out/bin
      mv $out/bundle/Ladybird.app $out/Applications
      png2icns "$out/Applications/Ladybird.app/Contents/Resources/app_icon.icns" \
        ${finalAttrs.src}/UI/Icons/macos/app_icon.iconset/icon_{16x16,32x32,128x128,256x256,512x512,512x512@2x}.png
      makeWrapper "$out/Applications/Ladybird.app/Contents/MacOS/ladybird" "$out/bin/Ladybird"
    '';

    postFixup = lib.optionalString stdenv.hostPlatform.isDarwin ''
      # Use the non-release entitlements (without the Apple-restricted
      # com.apple.developer.web-browser.public-key-credential, which causes AMFI
      # to SIGKILL ad-hoc signed binaries on macOS).
      rcodesign sign \
        --entitlements-xml-file UI/ladybird.entitlements \
        "$out/Applications/Ladybird.app"
    '';

    meta = (prev.meta or { }) // {
      description = "Ladybird browser fork with --headless=emacs server mode for ladybird.el";
      homepage = "https://github.com/dakra/ladybird";
    };
  }
)
