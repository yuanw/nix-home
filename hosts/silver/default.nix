{ inputs, ... }:

{
  imports = [
    inputs.nixos-hardware.nixosModules.apple-macbook-pro-11-5
    inputs.disko.nixosModules.disko
    inputs.agenix.nixosModules.default
    ../../modules/beszel.nix
    ../../modules/scrutiny.nix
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
  nixpkgs.overlays = [ (import ../../packages) ];
}
