{
  lib,
  stdenv,
  stdenvNoCC,
  fetchurl,
  autoPatchelfHook,
  pipewire,
}:
let
  version = "0.2.0";
  inherit (stdenvNoCC.hostPlatform) system isDarwin isLinux;
  sources = {
    aarch64-darwin = {
      artifact = "zweipunkt-${version}-macos-arm64.tar.xz";
      hash = "sha256-GsgpeE1P/fiJiza6HmcXXogCyireFKWi+rLZZhWZJw8=";
    };
    x86_64-linux = {
      artifact = "zweipunkt-${version}-linux-x86_64.tar.xz";
      hash = "sha256-ZvffgwvttKiN1VbQm4RJkMo6pPPl8l775htadOc1ME0=";
    };
  };
  source = sources.${system} or (throw "zweipunkt: unsupported system ${system}");
in
# Prebuilt standalone headless server for ladybird.el from dakra/zweipunkt.
# On macOS the archive ships a relocatable Zweipunkt.app whose helpers and
# dylibs are @rpath-relative and already ad-hoc signed with entitlements, so
# dontFixup keeps the signatures intact.
stdenvNoCC.mkDerivation {
  pname = "zweipunkt";
  inherit version;

  strictDeps = true;
  src = fetchurl {
    url = "https://github.com/dakra/zweipunkt/releases/download/v${version}/${source.artifact}";
    inherit (source) hash;
  };

  nativeBuildInputs = lib.optionals isLinux [ autoPatchelfHook ];
  buildInputs = lib.optionals isLinux [
    stdenv.cc.cc.lib
    pipewire
  ];

  dontConfigure = true;
  dontBuild = true;
  dontFixup = isDarwin;

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    cp -a . "$out/"
    # Archive ships top-level LICENSE files; drop them so home-manager-path
    # does not collide with pkgs.dart's $out/LICENSE.
    rm -f "$out/LICENSE" "$out/LICENSES.txt" "$out/SOURCES.txt"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    grep -q "zweipunkt ${version}" <("$out/bin/zweipunkt" --version)
    runHook postInstallCheck
  '';

  meta = {
    description = "Headless Ladybird rendering server for ladybird.el";
    homepage = "https://github.com/dakra/zweipunkt";
    license = lib.licenses.bsd2;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    platforms = builtins.attrNames sources;
    mainProgram = "zweipunkt";
  };
}
