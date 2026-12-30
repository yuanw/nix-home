{
  lib,
  stdenv,
  stdenvNoCC,
  fetchurl,
  unzip,
  makeBinaryWrapper,
  autoPatchelfHook,
  writeShellApplication,
  curl,
  jq,
  nix,
}:
let
  pins = lib.importJSON ./sources.json;
  inherit (pins) version;
  inherit (stdenvNoCC.hostPlatform) system isDarwin isLinux;
  source = pins.${system} or (throw "switchblade: unsupported system ${system}");
in
# Prebuilt native Switchblade launcher from anomalyco/switchblade GitHub releases.
# On macOS the zip holds a Developer ID-signed, notarized Switchblade.app bundle,
# so dontFixup keeps the code signature intact.
stdenvNoCC.mkDerivation {
  pname = "switchblade";
  inherit version;

  strictDeps = true;
  src = fetchurl {
    url = "https://github.com/anomalyco/switchblade/releases/download/v${version}/${source.artifact}";
    hash = source.sha256;
  };

  dontUnpack = isLinux;
  sourceRoot = lib.optionalString isDarwin ".";

  nativeBuildInputs =
    lib.optionals isDarwin [
      unzip
      makeBinaryWrapper
    ]
    ++ lib.optionals isLinux [
      autoPatchelfHook
    ];

  buildInputs = lib.optionals isLinux [
    stdenv.cc.cc.lib
  ];

  dontConfigure = true;
  dontBuild = true;
  dontFixup = isDarwin;

  installPhase =
    if isDarwin then
      ''
        runHook preInstall

        mkdir -p "$out/Applications" "$out/bin"
        cp -a Switchblade.app "$out/Applications/"
        makeWrapper "$out/Applications/Switchblade.app/Contents/MacOS/switchblade" "$out/bin/switchblade"

        runHook postInstall
      ''
    else
      ''
        runHook preInstall

        install -Dm755 "$src" "$out/bin/switchblade"

        runHook postInstall
      '';

  doInstallCheck = isDarwin;
  installCheckPhase = ''
    runHook preInstallCheck
    "$out/bin/switchblade" --version | grep -q "${version}"
    runHook postInstallCheck
  '';

  passthru.updateScript = writeShellApplication {
    name = "update-switchblade";
    runtimeInputs = [
      curl
      jq
      nix
    ];
    text = ''
      file=packages/switchblade/sources.json
      tag=$(curl -fsSL https://api.github.com/repos/anomalyco/switchblade/releases/latest | jq -er '.tag_name')
      version="''${tag#v}"

      darwin_artifact="Switchblade-''${version}-macos-arm64.zip"
      linux_artifact="switchblade-''${version}-linux-x64"

      darwin_url="https://github.com/anomalyco/switchblade/releases/download/''${tag}/''${darwin_artifact}"
      linux_url="https://github.com/anomalyco/switchblade/releases/download/''${tag}/''${linux_artifact}"

      darwin_raw=$(nix-prefetch-url --type sha256 "$darwin_url")
      linux_raw=$(nix-prefetch-url --type sha256 "$linux_url")

      darwin_sri=$(nix hash to-sri --type sha256 "$darwin_raw")
      linux_sri=$(nix hash to-sri --type sha256 "$linux_raw")

      staged=$(mktemp "$file.XXXXXX")
      trap 'rm -f "$staged"' EXIT
      jq -n \
        --arg version "$version" \
        --arg da "$darwin_artifact" --arg ds "$darwin_sri" \
        --arg la "$linux_artifact" --arg ls "$linux_sri" \
        '{
          version: $version,
          "aarch64-darwin": { artifact: $da, sha256: $ds },
          "x86_64-linux": { artifact: $la, sha256: $ls }
        }' > "$staged"
      chmod --reference="$file" "$staged"
      mv "$staged" "$file"
    '';
  };

  meta = {
    description = "A small, sharp native keyboard launcher written in Blood";
    homepage = "https://github.com/anomalyco/switchblade";
    license = lib.licenses.mit;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    platforms = [
      "aarch64-darwin"
      "x86_64-linux"
    ];
    mainProgram = "switchblade";
  };
}
