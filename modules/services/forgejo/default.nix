{ lib, ... }:
{
  _class = "clan.service";

  manifest = {
    name = "forgejo";
    description = "Self-hosted Git forge (Forgejo) with server and Caddy reverse-proxy roles.";
    categories = [ "Development" ];
    readme = builtins.readFile ./README.md;
  };

  roles = {
    server = {
      description = "Runs the Forgejo server with database, Git LFS, SSH, and optional Homepage/Uptime Kuma registration.";

      interface =
        { lib, ... }:
        {
          options = {
            domain = lib.mkOption {
              type = lib.types.str;
              default = "yuanw.me";
              description = "Base domain for Forgejo's public URL.";
            };

            subdomain = lib.mkOption {
              type = lib.types.str;
              default = "git";
              description = "Subdomain served as <subdomain>.<domain> and registered on the proxy role.";
            };

            port = lib.mkOption {
              type = lib.types.port;
              default = 3004;
              description = "Local HTTP listen port for Forgejo.";
            };

            sshDomain = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
              description = ''
                Hostname advertised in SSH clone URLs (`SSH_DOMAIN`).
                Defaults to `<serverMachine>.lan` when a remote machine holds the `proxy` role,
                otherwise `<subdomain>.<domain>`.
              '';
            };

            sshPort = lib.mkOption {
              type = lib.types.port;
              default = 22;
              description = "SSH port advertised in clone URLs.";
            };

            disableSsh = lib.mkOption {
              type = lib.types.bool;
              default = false;
              description = "Disable Git over SSH.";
            };

            disableRegistration = lib.mkOption {
              type = lib.types.bool;
              default = true;
              description = "Disable public self-registration (create users with `forgejo-cli admin user create`).";
            };

            cookieSecure = lib.mkOption {
              type = lib.types.bool;
              default = true;
              description = "Mark session cookies as HTTPS-only.";
            };

            database.type = lib.mkOption {
              type = lib.types.enum [
                "postgres"
                "sqlite3"
                "mysql"
              ];
              default = "postgres";
              description = "Database backend for Forgejo.";
            };

            lfs.enable = lib.mkOption {
              type = lib.types.bool;
              default = true;
              description = "Enable Git LFS support.";
            };

            actions.enable = lib.mkOption {
              type = lib.types.bool;
              default = true;
              description = "Enable built-in Forgejo Actions support.";
            };

            dump.enable = lib.mkOption {
              type = lib.types.bool;
              default = true;
              description = "Enable periodic `forgejo dump` backups.";
            };

            extraSettings = lib.mkOption {
              type = lib.types.attrsOf (lib.types.attrsOf lib.types.anything);
              default = { };
              description = "Additional `services.forgejo.settings` sections/keys merged over the defaults.";
            };
          };
        };

      perInstance =
        {
          settings,
          roles,
          machine,
          ...
        }:
        {
          nixosModule =
            {
              config,
              options,
              pkgs,
              ...
            }:
            let
              fqdn = "${settings.subdomain}.${settings.domain}";
              proxyMachines = lib.attrNames (roles.proxy.machines or { });
              hasRemoteProxy = (lib.filter (m: m != machine.name) proxyMachines) != [ ];
              sshDomain =
                if settings.sshDomain != null then
                  settings.sshDomain
                else if hasRemoteProxy then
                  "${machine.name}.lan"
                else
                  fqdn;
              baseSettings = {
                DEFAULT.APP_NAME = "Forgejo";
                server = {
                  DOMAIN = fqdn;
                  ROOT_URL = "https://${fqdn}/";
                  HTTP_ADDR = if hasRemoteProxy then "0.0.0.0" else "127.0.0.1";
                  HTTP_PORT = settings.port;
                  DISABLE_SSH = settings.disableSsh;
                  SSH_DOMAIN = sshDomain;
                  SSH_PORT = settings.sshPort;
                };
                service = {
                  DISABLE_REGISTRATION = settings.disableRegistration;
                };
                session = {
                  COOKIE_SECURE = settings.cookieSecure;
                };
              }
              // lib.optionalAttrs settings.actions.enable {
                actions = {
                  ENABLED = true;
                  DEFAULT_ACTIONS_URL = "github";
                };
              };
            in
            lib.mkMerge [
              {
                services.forgejo = {
                  enable = true;
                  database.type = settings.database.type;
                  lfs.enable = settings.lfs.enable;
                  dump.enable = settings.dump.enable;
                  settings = lib.recursiveUpdate baseSettings settings.extraSettings;
                };

                networking.firewall.allowedTCPPorts = lib.mkIf hasRemoteProxy [ settings.port ];

                # Convenience wrapper with FORGEJO_WORK_DIR / FORGEJO_CUSTOM preset
                # for `sudo -u forgejo forgejo-cli admin user create ...`.
                environment.systemPackages = [
                  (pkgs.writeShellScriptBin "forgejo-cli" ''
                    export FORGEJO_WORK_DIR=${lib.escapeShellArg config.services.forgejo.stateDir}
                    export FORGEJO_CUSTOM=${lib.escapeShellArg config.services.forgejo.customDir}
                    exec ${lib.getExe config.services.forgejo.package} "$@"
                  '')
                ];
              }
              (lib.optionalAttrs (options ? my && options.my ? homepage) {
                my.homepage.services.Forgejo = {
                  icon = "forgejo.png";
                  href = "https://${fqdn}";
                  description = "Self-hosted Git forge";
                  ping = "http://127.0.0.1:${toString settings.port}";
                };
              })
              (lib.optionalAttrs (options ? my && options.my ? uptime-kuma) {
                my.uptime-kuma.monitors.forgejo = {
                  port = settings.port;
                  path = "/api/healthz";
                };
              })
            ];
        };
    };

    proxy = {
      description = "Reverse-proxies Forgejo HTTPS traffic via `my.caddy` to the Forgejo server machine.";

      interface =
        { lib, ... }:
        {
          options = {
            serverHost = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
              description = "Override upstream hostname for the Forgejo server (defaults to `<serverMachine>.lan`, or `127.0.0.1` if co-located).";
            };
          };
        };

      perInstance =
        {
          settings,
          roles,
          machine,
          ...
        }:
        {
          nixosModule =
            let
              serverNames = lib.attrNames (roles.server.machines or { });
              serverName =
                if lib.length serverNames != 1 then
                  throw "The forgejo proxy role requires exactly one server machine, but ${toString (lib.length serverNames)} were defined."
                else
                  lib.head serverNames;
              serverSettings = roles.server.machines.${serverName}.settings;
              upstreamHost =
                if settings.serverHost != null then
                  settings.serverHost
                else if serverName == machine.name then
                  "127.0.0.1"
                else
                  "${serverName}.lan";
            in
            {
              my.caddy.services.${serverSettings.subdomain} = {
                host = upstreamHost;
                port = serverSettings.port;
              };
            };
        };
    };
  };
}
