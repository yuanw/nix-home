{
  lib,
  stdenv,
  fetchFromGitHub,
  melpaBuild,
  writeText,
  zig_0_17,
  runCommand,
  runtimeShell,
  apple-sdk ? null,
}:

let
  version = "0.1.0-unstable-2026-11-24";
  rev = "ca3cbfbe3b7904afa9613ebcb53006ed0b5ab2b3";
  isDarwin = stdenv.hostPlatform.isDarwin;
  moduleExt = stdenv.hostPlatform.extensions.sharedLibrary;

  src = fetchFromGitHub {
    owner = "dakra";
    repo = "ladybird.el";
    inherit rev;
    hash = "sha256-DoeInCKbdndEs7Bp9UVUboNURLyAzhuOCD+8MRDCpso=";
  };

  appleSdkZigShims =
    if isDarwin then
      runCommand "apple-sdk-zig-shims" { } ''
        mkdir -p "$out/bin"

        cat > "$out/bin/xcode-select" <<'EOF'
        #!${runtimeShell}
        if [ "$1" = "--print-path" ]; then
          echo "${apple-sdk}/Platforms/MacOSX.platform/Developer"
          exit 0
        fi
        echo "unsupported xcode-select invocation: $*" >&2
        exit 1
        EOF

        cat > "$out/bin/xcrun" <<'EOF'
        #!${runtimeShell}
        if [ "$1" = "--sdk" ] && [ "$3" = "--show-sdk-path" ]; then
          echo "${apple-sdk.sdkroot}"
          exit 0
        fi
        echo "unsupported xcrun invocation: $*" >&2
        exit 1
        EOF

        chmod +x "$out/bin/xcode-select" "$out/bin/xcrun"
      ''
    else
      null;

  ladybirdModule = stdenv.mkDerivation {
    pname = "ladybird-module";
    inherit version src;

    nativeBuildInputs = [
      zig_0_17
    ]
    ++ lib.optionals isDarwin [ appleSdkZigShims ];

    buildInputs = lib.optionals isDarwin [ apple-sdk ];

    env = lib.optionalAttrs isDarwin {
      DEVELOPER_DIR = "${apple-sdk}/Platforms/MacOSX.platform/Developer";
      SDKROOT = apple-sdk.sdkroot;
    };

    dontConfigure = true;

    buildPhase = ''
      runHook preBuild
      export ZIG_GLOBAL_CACHE_DIR="$TMPDIR/zig-cache"
      export ZIG_LOCAL_CACHE_DIR="$TMPDIR/zig-local-cache"
      zig build --prefix "$out" -Doptimize=ReleaseFast -Dcpu=baseline
      runHook postBuild
    '';

    dontInstall = true;
  };
in
melpaBuild {
  pname = "ladybird";
  inherit version src;

  preBuild = ''
    install -m 555 "${ladybirdModule}/ladybird-module${moduleExt}" "ladybird-module${moduleExt}"
    install -m 444 "${ladybirdModule}/ladybird-module.version" "ladybird-module.version"
  '';

  recipe = writeText "recipe" ''
    (ladybird
     :repo "dakra/ladybird.el"
     :fetcher github
     :files ("lisp/*.el" "ladybird-module${moduleExt}" "ladybird-module.version"))
  '';

  passthru = {
    module = ladybirdModule;
  };

  meta = with lib; {
    description = "Ladybird browser pages rendered in an Emacs 32 canvas image";
    homepage = "https://github.com/dakra/ladybird.el";
    license = licenses.gpl3Plus;
    platforms = platforms.unix;
  };
}
