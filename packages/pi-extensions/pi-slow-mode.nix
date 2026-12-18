# nix-prefetch-github rytswd pi-agent-extensions --rev <rev>
{ fetchFromGitHub, mkPiExtension, ... }:
let
  rev = "86a272f3652211ab8bd31f447b5614849223386c";
in
mkPiExtension {
  pname = "pi-slow-mode.ts";
  version = "0-unstable-2026-12-15";
  src = fetchFromGitHub {
    owner = "rytswd";
    repo = "pi-agent-extensions";
    inherit rev;
    hash = "sha256-kshnUaZR9SJZCDlkzsVuIVmHGpOAXD463+wPwOsRR+Q=";
  };
  tsPath = "slow-mode/index.ts";
}
