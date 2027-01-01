# Compiles the Switchblade schema=2 pass-copy WebAssembly plugin with Blood.
#
# Uses blood-nix's `blood_0_0_30` (same pin as `packages/switchblade`) and the
# plugin SDK (`libs/plugin`, `plugins/wasm`, `scripts/build-plugin.sh`) from
# `pkgs.switchblade.src`. The local 127.0.0.1 helper URL is substituted into
# the guest at build time.
{
  lib,
  pkgs,
  helperPort ? 18423,
}:
let
  helperUrl = "http://127.0.0.1:${toString helperPort}";

  # Keep in sync with packages/switchblade/package.nix `toolchain`.
  blood = pkgs.blood_0_0_30;
  switchbladeSdk = pkgs.switchblade.src;

  guestPlugin = pkgs.replaceVars ./plugin.blood {
    inherit helperUrl;
  };

  manifest = pkgs.writeText "switchblade-pass-copy.toml" ''
    schema = 2
    abi = 1
    slug = "pass-copy"
    title = "Pass"
    version = "0.1.0"
    icon = "key.fill"
    tint = "amber"
    wasm = "plugin.wasm"

    [budget]
    memory_mb = 16

    [capabilities]
    http = ["${helperUrl}"]
    clipboard = "write"
    notify = true
    sensitive = true

    [[commands]]
    name = "copy"
    title = "Pass Copy"
    mode = "view"
    keywords = ["pass", "password", "gpg", "secret"]
  '';
in
pkgs.stdenvNoCC.mkDerivation {
  pname = "switchblade-plugin-pass-copy";
  version = "0.1.0";

  dontUnpack = true;
  dontConfigure = true;

  nativeBuildInputs = [
    blood
    blood.lld
  ];

  env = {
    SWITCHBLADE_BLOOD = lib.getExe blood;
    BLOOD_STD_STORE = "${blood}/libexec/blood/std-store";
  };

  buildPhase = ''
    runHook preBuild

    export HOME="$TMPDIR/blood-home"
    mkdir -p "$HOME"

    sdk="$TMPDIR/switchblade-sdk"
    mkdir -p "$sdk"
    cp -a ${switchbladeSdk}/libs ${switchbladeSdk}/plugins ${switchbladeSdk}/scripts "$sdk/"
    chmod -R u+w "$sdk"

    guest="$sdk/plugins/pass-copy"
    mkdir -p "$guest"
    cp ${./package.blood} "$guest/package.blood"
    cp ${guestPlugin} "$guest/plugin.blood"

    bash "$sdk/scripts/build-plugin.sh" "$guest" -o "$TMPDIR/plugin.wasm"

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    install -m0644 "$TMPDIR/plugin.wasm" "$out/plugin.wasm"
    install -m0644 ${manifest} "$out/switchblade.toml"
    runHook postInstall
  '';

  meta = {
    description = "Switchblade schema=2 WebAssembly plugin for GNU pass (Blood)";
    homepage = "https://github.com/anomalyco/switchblade";
    license = lib.licenses.mit;
    platforms = blood.meta.platforms or lib.platforms.unix;
  };
}
