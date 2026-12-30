# Compiles the standalone freestanding C WebAssembly plugin (`plugin.wasm`) and
# its `schema = 2` Switchblade manifest (`switchblade.toml`).
{
  lib,
  pkgs,
  helperPort ? 18423,
}:
let
  helperUrl = "http://127.0.0.1:${toString helperPort}";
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
pkgs.runCommand "switchblade-plugin-pass-copy"
  {
    nativeBuildInputs = [
      pkgs.llvmPackages.clang-unwrapped
      pkgs.llvmPackages.lld
    ];
  }
  ''
    mkdir -p "$out"
    cp ${manifest} "$out/switchblade.toml"

    clang \
      --target=wasm32 \
      -ffreestanding \
      -fno-builtin \
      -nostdlib \
      -O2 \
      -Wall -Wextra -Werror \
      -DPASS_HELPER_URL=${lib.escapeShellArg ''"${helperUrl}"''} \
      -Wl,--no-entry \
      -Wl,--export-memory \
      -Wl,--allow-undefined \
      -Wl,--initial-memory=2097152 \
      -Wl,--max-memory=8388608 \
      -o "$out/plugin.wasm" \
      ${./plugin.c}
  ''
