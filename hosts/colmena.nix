{ inputs, ... }:
let
  inherit (inputs) colmena;
in
{
  flake.colmenaHive = colmena.lib.makeHive {

    meta = {
      nixpkgs = import inputs.nixpkgs {
        localSystem.system = "x86_64-linux";
        config.allowUnfree = true;
        overlays = [ ];
      };
      nodeNixpkgs = { };
      specialArgs = {
        inherit inputs;
        isDarwin = false;
        isNixOS = true;
        nurNoPkg = null;
      };
    };

    defaults =
      { ... }:
      {
        nixpkgs.config.allowUnfree = true;
      };

    # asche, misfit, silver, and dgx-spark have migrated to Clan (hosts/clan.nix).
  };
}
