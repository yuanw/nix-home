{
  self,
  inputs,
  withSystem,
  ...
}:
let
  mkDarwinSystem =
    hostname: sys: addtionsModule:
    withSystem sys (
      {
        config,
        inputs',
        system,
        ...
      }:
      import ../lib/mk-darwin-system.nix {
        inherit
          inputs
          inputs'
          config
          hostname
          addtionsModule
          system
          ;
      }
    );
in
{
  flake = {
    # Exported so external flakes (e.g. nix-home-private) can build darwin hosts
    # while closing over nix-home's own flake-parts inputs' (including nix-casks).
    lib.mkDarwinSystem =
      {
        hostname,
        system ? "aarch64-darwin",
        module,
      }:
      mkDarwinSystem hostname system module;

    nixosConfigurations = {
      # aws = inputs.nixpkgs.lib.nixosSystem {
      #   system = "x86_64-linux";
      #   modules = [
      #     { nixpkgs.overlays = [ inputs.agenix.overlays.default ]; }
      #     inputs.agenix.nixosModules.age
      #     ../modules/aws.nix
      #     ../modules/agenix.nix
      #   ];
      # };

      asche = withSystem "x86_64-linux" (
        {
          config,
          inputs',
          system,
          ...
        }:
        inputs.nixpkgs.lib.nixosSystem {
          specialArgs = {
            isDarwin = false;
            isNixOS = true;
            hostname = "asche";
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
            inherit inputs inputs';
          };

          modules = [
            {
              nixpkgs.hostPlatform = system;
            }
            inputs.colmena.nixosModules.deploymentOptions
            inputs.home-manager.nixosModules.home-manager
            {
              home-manager = {
                useGlobalPkgs = true;
                useUserPackages = true;
                sharedModules = [
                  inputs.betterfox.homeModules.betterfox
                  inputs.catppuccin.homeModules.catppuccin
                  inputs.agent-bundle.homeManagerModules.default
                  inputs.direnv-instant.homeModules.direnv-instant
                  inputs.mics-skills.homeModules.default
                  inputs.mcp-servers-nix.homeManagerModules.default
                  inputs.pi-flake.homeModules.default
                  inputs.vicinae.homeManagerModules.default
                  (import ../modules/helpers/mergetools.nix)
                ];
                backupFileExtension = "hm-bak";
                extraSpecialArgs = { inherit inputs; };
              };
            }
            ./asche
          ];
        }
      );
      # misfit, silver, and dgx-spark are managed by Clan (hosts/clan.nix) and
      # exported as self.nixosConfigurations.* via clan-core.flakeModules.default.
    };
    # mist is managed by Clan (hosts/clan.nix) and exported as
    # self.darwinConfigurations.mist via clan-core.flakeModules.default.
    darwinConfigurations = {
      ci = mkDarwinSystem "ci" "aarch64-darwin" ./mist.nix;
    };
  };
  perSystem =
    { ... }:
    {
      packages.asche = self.nixosConfigurations.asche.config.system.build.toplevel;
      packages.misfit = self.nixosConfigurations.misfit.config.system.build.toplevel;
      packages.silver = self.nixosConfigurations.silver.config.system.build.toplevel;
      packages.dgx-spark = self.nixosConfigurations.dgx-spark.config.system.build.toplevel;
      packages.ci = self.darwinConfigurations.ci.system;
      packages.mist = self.darwinConfigurations.mist.system;
    };
}
