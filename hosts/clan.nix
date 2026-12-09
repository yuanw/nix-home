{
  inputs,
  withSystem,
  ...
}:
{
  clan = {
    meta.name = "yuanw-home";
    directory = ./..;

    specialArgs = {
      inherit inputs;
      isDarwin = false;
      isNixOS = true;
    };

    inventory.machines = {
      silver = {
        deploy = {
          targetHost = "root@silver.lan";
          forwardAgent = true;
        };
      };
      misfit = {
        deploy = {
          targetHost = "root@misfit";
          forwardAgent = true;
        };
      };
    };

    machines = {
      silver = withSystem "x86_64-linux" (
        {
          config,
          inputs',
          system,
          ...
        }:
        {
          imports = [ ./silver ];
          nixpkgs.hostPlatform = system;
          # Build on silver for the pilot (matches current Colmena behavior; can
          # switch to root@misfit once misfit is migrated, or pass --build-host).
          clan.core.networking.buildHost = "root@silver.lan";
          _module.args = {
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
          };
        }
      );

      misfit = withSystem "x86_64-linux" (
        {
          config,
          inputs',
          system,
          ...
        }:
        {
          imports = [ ./misfit ];
          nixpkgs.hostPlatform = system;
          clan.core.networking.buildHost = "root@misfit";
          _module.args = {
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
          };
        }
      );
    };
  };
}
