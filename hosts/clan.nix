{
  inputs,
  lib,
  withSystem,
  ...
}:
{
  clan = {
    meta.name = "yuanw-home";
    directory = ./..;

    specialArgs = {
      inherit inputs;
    };

    modules = {
      forgejo = ../modules/services/forgejo/default.nix;
    };

    inventory.machines = {
      silver = {
        tags = [ "server" ];
        deploy = {
          targetHost = "yuanw@silver.lan";
          forwardAgent = true;
        };
      };
      misfit = {
        tags = [ "server" ];
        deploy = {
          targetHost = "yuan@misfit";
          forwardAgent = true;
        };
      };
      dgx-spark = {
        tags = [ "server" ];
        deploy = {
          targetHost = "yuanw@dgx-spark";
          forwardAgent = true;
        };
      };
      asche = {
        deploy = {
          targetHost = "yuanw@asche";
          forwardAgent = true;
        };
      };
      edge = {
        deploy = {
          # Tailscale IP (stable): works from both mist and misfit (buildHost),
          # even though misfit runs with --accept-dns=false.
          targetHost = "yuan@100.84.232.77";
          forwardAgent = true;
        };
      };
      mist = {
        machineClass = "darwin";
        deploy.targetHost = "localhost";
      };
    };

    inventory.instances = {
      server = {
        module = {
          name = "importer";
          input = "clan-core";
        };
        roles.default = {
          tags.server = { };
          extraModules = [ ../modules/server.nix ];
        };
      };

      monitoring = {
        module = {
          name = "monitoring";
          input = "clan-core";
        };
        roles = {
          client = {
            # Explicitly exclude the public `edge` VPS from LAN monitoring
            # credentials (loki-auth / mimir-auth).
            tags.server = { };
            machines.asche = { };
            settings.useSSL = true;
          };
          server.machines.silver.settings = {
            grafana.enable = true;
            host = "monitoring.yuanw.me";
            proxy.enable = false;
            proxy.useSSL = true;
          };
        };
      };

      forgejo = {
        module = {
          name = "forgejo";
          input = "self";
        };
        roles = {
          server.machines.silver.settings = {
            domain = "yuanw.me";
            subdomain = "git";
            port = 3004;
            sshDomain = "silver.lan";
          };
          proxy.machines.misfit = { };
        };
      };

      user-yuan = {
        module = {
          name = "users";
          input = "clan-core";
        };
        roles.default = {
          tags.server = { };
          settings = {
            user = "yuan";
            groups = [ "wheel" ];
            share = true;
            prompt = true;
            openssh.authorizedKeys.keys = [
              "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca"
              "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFpYgmWwtRG7vlRbtWheYrtHl9E9qx84sdU+YlE8w+CZ me@yuanwang.ca"
            ];
          };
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
          _module.args = {
            isDarwin = false;
            isNixOS = true;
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
          _module.args = {
            isDarwin = false;
            isNixOS = true;
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
          };
        }
      );

      edge = withSystem "x86_64-linux" (
        {
          config,
          inputs',
          system,
          ...
        }:
        {
          imports = [ ./edge ];
          nixpkgs.hostPlatform = system;
          # Build on misfit (x86_64-linux) or locally on edge once installed.
          clan.core.networking.buildHost = "yuan@misfit";
          _module.args = {
            isDarwin = false;
            isNixOS = true;
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
          };
        }
      );

      dgx-spark = withSystem "aarch64-linux" (
        {
          config,
          inputs',
          system,
          ...
        }:
        {
          imports = [
            inputs.home-manager.nixosModules.home-manager
            ./dgx-spark
          ];
          # Pin pkgs to inputs.nixpkgs-spark (graham33/nixos-dgx-spark's pin;
          # see flake.nix) so linux-7.0.14-nvidia and CUDA 13.2 stay on the
          # working pin instead of rebuilding against nixos-unstable. NixOS
          # still applies nixpkgs.overlays from hosts/dgx-spark/default.nix via
          # pkgs.appendOverlays.
          nixpkgs.pkgs = import inputs.nixpkgs-spark {
            localSystem.system = system;
            config = {
              allowUnfree = true;
              cudaSupport = true;
              cudaCapabilities = [
                "12.0"
                "12.1"
              ];
              permittedInsecurePackages = [
                "python3.13-vllm-0.16.0"
              ];
            };
            # Clan evaluates NixOS modules from inputs.nixpkgs (27.05), while
            # pkgs stays on the nixpkgs-spark (26.11) pin. Bridge module/pkgs
            # interface skew without rebuilding the pinned package set:
            # - systemd/user.nix checks systemd.{withStorage,withVmspawn}
            # - systemd/{initrd,shutdown}.nix pass `symlinks` / `{ contents }`
            #   to makeInitrdNG and makeInitrdNGTool
            overlays = [
              (_final: prev: {
                systemd = prev.systemd // {
                  withStorage = prev.systemd.withStorage or false;
                  withVmspawn = prev.systemd.withVmspawn or false;
                };
                inherit (inputs.nixpkgs.legacyPackages.${system})
                  makeInitrdNG
                  makeInitrdNGTool
                  ;
              })
            ];
          };
          nixpkgs.config = lib.mkForce { };
          # Skip building the configuration.nix(5) manpage on dgx-spark: NixOS
          # 27.05's sandboxed lazy-options.json fails when mixing 27.05 modules
          # with the pinned nixpkgs-spark 26.11 package set.
          documentation.nixos.enable = false;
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
              inputs.rex.homeManagerModules.default
              inputs.vicinae.homeManagerModules.default
              (import ../modules/helpers/mergetools.nix)
            ];
            backupFileExtension = "hm-bak";
            extraSpecialArgs = { inherit inputs; };
          };
          _module.args = {
            isDarwin = false;
            isNixOS = true;
            hostname = "dgx-spark";
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
          };
        }
      );

      asche = withSystem "x86_64-linux" (
        {
          config,
          inputs',
          system,
          ...
        }:
        {
          imports = [
            inputs.home-manager.nixosModules.home-manager
            ./asche
          ];
          nixpkgs.hostPlatform = system;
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
              inputs.rex.homeManagerModules.default
              inputs.vicinae.homeManagerModules.default
              (import ../modules/helpers/mergetools.nix)
            ];
            backupFileExtension = "hm-bak";
            extraSpecialArgs = { inherit inputs; };
          };
          _module.args = {
            isDarwin = false;
            isNixOS = true;
            hostname = "asche";
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { localSystem.system = system; };
            };
          };
        }
      );

      mist = withSystem "aarch64-darwin" (
        {
          config,
          inputs',
          system,
          ...
        }:
        {
          imports = [
            inputs.nix-darwin-login-items.darwinModules.default
            inputs.home-manager.darwinModules.home-manager
            ./mist.nix
          ];
          nixpkgs.hostPlatform = system;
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
              inputs.rex.homeManagerModules.default
              inputs.vicinae.homeManagerModules.default
              (import ../modules/helpers/mergetools.nix)
            ];
            backupFileExtension = "hm-bak";
            extraSpecialArgs = { inherit inputs; };
          };
          _module.args = {
            isDarwin = true;
            isNixOS = false;
            hostname = "mist";
            inherit inputs';
            packages = config.packages;
            nurNoPkg = import inputs.nur {
              nurpkgs = import inputs.nixpkgs { inherit system; };
            };
          };
        }
      );
    };
  };
}
