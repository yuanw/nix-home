{ inputs, ... }:
{
  imports = [
    inputs.disko.nixosModules.disko
    ./disk-config.nix
    ./configuration.nix
  ];

  nixpkgs.overlays = [
    (import ../../packages)
  ];
}
