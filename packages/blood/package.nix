{
  lib,
  stdenv,
  stdenvNoCC,
  fetchurl,
  fetchzip,
  makeWrapper,
  makeBinaryWrapper,
  patchelf,
  glibc,
  llvmPackages,
  writeShellApplication,
  coreutils,
  curl,
  gawk,
  jq,
  nix,
  python3,
}:
let
  inherit (stdenvNoCC.hostPlatform) isDarwin isLinux system;
  pins = lib.importJSON ./sources.json;
  inherit (pins) version;
  releaseBase = "https://github.com/anomalyco/blood/releases/download/v${version}";
  artifacts = {
    aarch64-darwin = "blood-${version}-macos-arm64.tar.gz";
    aarch64-linux = "blood-${version}-linux-arm64.tar.gz";
    x86_64-linux = "blood-${version}-linux-x86_64.tar.gz";
  };
  artifact = artifacts.${system} or (throw "blood: unsupported system ${system}");
  # Matched source tree at the exact release tag, used on Linux to re-seal
  # std-store against the patchelf'd blood binary (sysroot.k2 binds the exact
  # image hash of the compiler binary, so patching the ELF invalidates the
  # prebuilt std-store shipped in the release tarball).
  bloodSrc = fetchzip {
    url = "https://github.com/anomalyco/blood/archive/refs/tags/v${version}.tar.gz";
    hash = pins.srcHash;
  };
  runtimeTools = [
    llvmPackages.clang
    llvmPackages.lld
    llvmPackages.llvm
  ];
in
# Prebuilt Blood compiler toolchain (blood, blood-dev, std-store, bundled docs
# and agent skill) from https://github.com/anomalyco/blood/releases.
#
# Platform notes:
# - aarch64-darwin: links only /usr/lib/libSystem.B.dylib, so dontFixup keeps
#   the binary byte-for-byte identical and the shipped std-store verifies as-is.
# - Linux (x86_64/aarch64): patchelf updates blood and blood-dev for Nix's
#   dynamic linker/glibc, then re-seals std-store from the matching tag source
#   so sysroot.k2 (and x86_64 dev-runtime) matches the patched binary.
# - Nix normalizes store mtimes to epoch 1, so Blood's first check re-certifies
#   std proofs once into $XDG_CACHE_HOME/blood/k2-std and reuses them thereafter.
# - Run passthru.updateScript (`just update-blood`) from the repo root to bump
#   packages/blood/sources.json.
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "blood";
  inherit version;

  strictDeps = true;
  src = fetchurl {
    url = "${releaseBase}/${artifact}";
    hash = pins.hashes.${system};
  };

  nativeBuildInputs = [
    (if isDarwin then makeWrapper else makeBinaryWrapper)
  ]
  ++ lib.optionals isLinux ([ patchelf ] ++ runtimeTools);

  unpackPhase = ''
    runHook preUnpack
    mkdir -p source
    tar -xzf "$src" -C source
    cd source
    runHook postUnpack
  '';

  dontConfigure = true;
  dontBuild = true;
  # Preserve exact binary bytes after sealing std-store (sysroot.k2 binds the
  # compiler image hash; stripping or auto-patching would break it).
  dontFixup = true;

  installPhase = ''
    runHook preInstall

    libexec="$out/libexec/blood"
    mkdir -p "$libexec" "$out/bin"

    install -m755 blood "$libexec/blood"
    if [ -f blood-dev ]; then
      install -m755 blood-dev "$libexec/blood-dev"
    fi
    if [ -d share ]; then
      cp -R share "$libexec/share"
    fi
    for doc in LICENSE README.md THIRD-PARTY-NOTICES.md UNICODE-LICENSE.txt; do
      if [ -f "$doc" ]; then
        install -m644 "$doc" "$libexec/$doc"
      fi
    done

    ${
      if isDarwin then
        ''
          cp -R std-store "$libexec/std-store"

          # Basename must stay `clang' because Blood checks the compiler driver's
          # basename for LTO/PGO/macOS flags. Clearing Nix-injected DEVELOPER_DIR
          # and SDKROOT prevents /usr/bin/clang's xcrun shim from redirecting back
          # to Nix's clang-wrapper inside direnv/nix-shell devShells.
          mkdir -p "$libexec/cc"
          cat > "$libexec/cc/clang" <<'EOF'
          #!/bin/sh
          case "''${DEVELOPER_DIR:-}" in /nix/store/*) unset DEVELOPER_DIR ;; esac
          case "''${SDKROOT:-}" in /nix/store/*) unset SDKROOT ;; esac
          exec /usr/bin/clang "$@"
          EOF
          chmod 0755 "$libexec/cc/clang"
        ''
      else
        ''
          # patchelf 0.19 can corrupt binaries if interpreter is set before rpath
          for bin in "$libexec/blood" "$libexec/blood-dev"; do
            if [ -f "$bin" ]; then
              chmod u+w "$bin"
              patchelf --set-rpath "${
                lib.makeLibraryPath [
                  glibc
                  stdenv.cc.cc.lib
                ]
              }" "$bin"
              patchelf --set-interpreter "$(cat ${stdenv.cc}/nix-support/dynamic-linker)" "$bin"
              chmod 0555 "$bin"
            fi
          done

          # Re-seal std-store against the patched blood binary image.
          mkdir -p "$TMPDIR/home" "$TMPDIR/cache" "$TMPDIR/tmp"
          sh "${bloodSrc}/tools/stage-bootstrap-ws.sh" "$TMPDIR/blood-src" "${bloodSrc}"
          chmod -R u+w "$TMPDIR/blood-src"
          (
            cd "$TMPDIR/blood-src"
            HOME="$TMPDIR/home" \
            XDG_CACHE_HOME="$TMPDIR/cache" \
            TMPDIR="$TMPDIR/tmp" \
            BLOOD_CALLS=off \
            BLOOD_STD_STORE=0 \
            BLOOD_OBJ_CACHE=0 \
            BLOOD_JOBS="$NIX_BUILD_CORES" \
            "$libexec/blood" build --std-store "$libexec/std-store"
          )
          chmod -R u+rwX,go+rX,go-w "$libexec/std-store"
        ''
    }

    # On macOS, default BLOOD_CC to our /usr/bin/clang shim outside Nix builds
    # so Blood uses Xcode CLT's native macOS SDK without Nix cc-wrapper's
    # --target mismatch warning (while still using Nix clang inside Nix build
    # sandboxes and honoring explicit BLOOD_CC overrides).
    makeWrapper "$libexec/blood" "$out/bin/blood" \
      ${lib.optionalString isDarwin ''--run "if [ -z \"\''${BLOOD_CC:-}\" ] && { [ -z \"\''${NIX_BUILD_TOP:-}\" ] || [ -n \"\''${IN_NIX_SHELL:-}\" ]; } && [ -x /usr/bin/clang ] && { [ -d /Library/Developer/CommandLineTools/usr/bin ] || [ -d /Applications/Xcode.app ]; }; then export BLOOD_CC='$libexec/cc/clang'; fi" \''}
      --suffix PATH : "${lib.makeBinPath runtimeTools}"
    if [ -f "$libexec/blood-dev" ]; then
      makeWrapper "$libexec/blood-dev" "$out/bin/blood-dev" \
        ${lib.optionalString isDarwin ''--run "if [ -z \"\''${BLOOD_CC:-}\" ] && { [ -z \"\''${NIX_BUILD_TOP:-}\" ] || [ -n \"\''${IN_NIX_SHELL:-}\" ]; } && [ -x /usr/bin/clang ] && { [ -d /Library/Developer/CommandLineTools/usr/bin ] || [ -d /Applications/Xcode.app ]; }; then export BLOOD_CC='$libexec/cc/clang'; fi" \''}
        --suffix PATH : "${lib.makeBinPath runtimeTools}"
    fi

    runHook postInstall
  '';

  doInstallCheck = true;

  installCheckPhase = ''
    runHook preInstallCheck

    grep -q "blood ${version}" <("$out/bin/blood" --version)
    if [ -x "$out/bin/blood-dev" ]; then
      "$out/bin/blood-dev" --version
    fi

    work=$(mktemp -d)
    trap 'rm -rf "$work"' EXIT
    mkdir -p "$work/home" "$work/cache"
    (
      cd "$work"
      export HOME="$work/home" XDG_CACHE_HOME="$work/cache" BLOOD_CALLS=off
      "$out/bin/blood" new probe
      cd "$work/probe"
      "$out/bin/blood" check
      "$out/bin/blood" test
      "$out/bin/blood" run
    )

    runHook postInstallCheck
  '';

  passthru = {
    skill = "${finalAttrs.finalPackage}/libexec/blood/share/skill";
    updateScript = writeShellApplication {
      name = "update-blood";
      runtimeInputs = [
        coreutils
        curl
        gawk
        jq
        nix
        python3
      ];
      text = ''
        file=packages/blood/sources.json
        release=$(curl -fsSL https://api.github.com/repos/anomalyco/blood/releases/latest)
        tag=$(jq -er '.tag_name' <<< "$release")
        version=''${tag#v}
        sums=$(curl -fsSL "https://github.com/anomalyco/blood/releases/download/$tag/SHA256SUMS.txt")

        hex_to_sri() {
          python3 -c 'import base64, sys; print("sha256-" + base64.b64encode(bytes.fromhex(sys.argv[1])).decode())' "$1"
        }

        hash_for() {
          asset=$1
          hex=$(awk -v name="$asset" '$2 == name || $2 == ("./" name) { print tolower($1); exit }' <<< "$sums")
          if [ -z "$hex" ]; then
            printf 'update-blood: missing %s in SHA256SUMS.txt for %s\n' "$asset" "$tag" >&2
            exit 1
          fi
          hex_to_sri "$hex"
        }

        darwin_hash=$(hash_for "blood-$version-macos-arm64.tar.gz")
        linux_arm64_hash=$(hash_for "blood-$version-linux-arm64.tar.gz")
        linux_x86_64_hash=$(hash_for "blood-$version-linux-x86_64.tar.gz")
        src_hash=$(nix --extra-experimental-features nix-command store prefetch-file --json --unpack \
          "https://github.com/anomalyco/blood/archive/refs/tags/$tag.tar.gz" | jq -er '.hash')

        staged=$(mktemp "$file.XXXXXX")
        trap 'rm -f "$staged"' EXIT
        jq -n \
          --arg version "$version" \
          --arg srcHash "$src_hash" \
          --arg aarch64_darwin "$darwin_hash" \
          --arg aarch64_linux "$linux_arm64_hash" \
          --arg x86_64_linux "$linux_x86_64_hash" \
          '{
            version: $version,
            srcHash: $srcHash,
            hashes: {
              "aarch64-darwin": $aarch64_darwin,
              "aarch64-linux": $aarch64_linux,
              "x86_64-linux": $x86_64_linux
            }
          }' > "$staged"
        chmod --reference="$file" "$staged"
        mv "$staged" "$file"
      '';
    };
  };

  meta = {
    description = "Memory-safe systems programming language with typed effects and a self-hosting compiler";
    homepage = "https://blood-lang.org";
    license = lib.licenses.mit;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    platforms = builtins.attrNames artifacts;
    mainProgram = "blood";
  };
})
