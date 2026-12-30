{ inputs, ... }:

{
  imports = [
    inputs.nixos-hardware.nixosModules.apple-macbook-pro-11-5
    ../../modules/cockpit.nix
    ../../modules/homepage.nix
    ../../modules/uptime-kuma.nix
    ../../modules/services/cache/harmonia.nix
    ../../modules/services/cache/push.nix
    ../../modules/services/monitoring/pcp.nix
    ./disk-config.nix
    ./configuration.nix
  ];

  # The repo's own packages, notably pcp (re-added here because upstream nixpkgs
  # removed it). Without this, services.pcp resolves pkgs.pcp and throws
  # "'pcp' has been removed".
  nixpkgs.overlays = [
    inputs.blood-nix.overlays.default
    (import ../../packages)
  ];
}
