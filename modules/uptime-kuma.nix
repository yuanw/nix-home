{
  config,
  options,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.my.uptime-kuma;
  tomlFormat = pkgs.formats.toml { };

  # Generate a directory of .toml files, one per declared monitor, for AutoKuma.
  monitorsDir = pkgs.linkFarm "autokuma-monitors" (
    lib.mapAttrsToList (
      id: monitor:
      let
        fields = {
          inherit (monitor) type interval name;
        }
        // lib.optionalAttrs (monitor.type == "http") {
          url =
            if monitor.url != null then
              monitor.url
            else
              "http://${monitor.host}:${toString monitor.port}${monitor.path}";
        }
        // lib.optionalAttrs (monitor.type == "port") {
          inherit (monitor) host port;
        };
      in
      {
        name = "${id}.toml";
        path = tomlFormat.generate "${id}.toml" fields;
      }
    ) cfg.monitors
  );
in
{
  options.my.uptime-kuma = {
    enable = lib.mkEnableOption "Uptime Kuma service monitor";

    port = lib.mkOption {
      type = lib.types.port;
      default = 3001;
      description = "Port for the Uptime Kuma web UI.";
    };

    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Bind 0.0.0.0 and open firewall (needed when Caddy runs on another host).";
    };

    domain = lib.mkOption {
      type = lib.types.str;
      default = "yuanw.me";
      description = "Base domain used for the Homepage link.";
    };

    subdomain = lib.mkOption {
      type = lib.types.str;
      default = "uptime-kuma";
      description = "Subdomain for the Uptime Kuma web UI.";
    };

    credentialsFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      example = "/run/agenix/uptime-kuma-credentials";
      description = ''
        EnvironmentFile with AUTOKUMA__KUMA__USERNAME and AUTOKUMA__KUMA__PASSWORD.
        When set, enables AutoKuma to declaratively sync `my.uptime-kuma.monitors`.
      '';
    };

    monitors = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule (
          { name, ... }:
          {
            options = {
              name = lib.mkOption {
                type = lib.types.str;
                default = name;
                description = "Display name shown in the Uptime Kuma dashboard.";
              };
              type = lib.mkOption {
                type = lib.types.enum [
                  "http"
                  "port"
                ];
                default = "http";
              };
              url = lib.mkOption {
                type = lib.types.nullOr lib.types.str;
                default = null;
                description = "Explicit URL for HTTP monitors (overrides host/port/path).";
              };
              host = lib.mkOption {
                type = lib.types.str;
                default = "127.0.0.1";
              };
              port = lib.mkOption {
                type = lib.types.nullOr lib.types.port;
                default = null;
                description = "TCP port to monitor (required for port monitors or HTTP monitors without url).";
              };
              path = lib.mkOption {
                type = lib.types.str;
                default = "";
                description = "URL path appended to the HTTP monitor URL.";
              };
              interval = lib.mkOption {
                type = lib.types.int;
                default = 60;
              };
            };
          }
        )
      );
      default = { };
      description = "Monitors declaratively managed via AutoKuma. Other modules append to this.";
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        services.uptime-kuma = {
          enable = true;
          settings = {
            HOST = if cfg.openFirewall then "0.0.0.0" else "127.0.0.1";
            PORT = toString cfg.port;
          };
        };

        networking.firewall.allowedTCPPorts = lib.mkIf cfg.openFirewall [ cfg.port ];

        # AutoKuma syncs declarative monitors into Uptime Kuma via its socket API
        # once `credentialsFile` is provided (create the admin account in the UI first).
        systemd.services.autokuma = lib.mkIf (cfg.credentialsFile != null) {
          description = "AutoKuma — declarative Uptime Kuma monitor sync";
          after = [ "uptime-kuma.service" ];
          requires = [ "uptime-kuma.service" ];
          wantedBy = [ "multi-user.target" ];
          environment = {
            AUTOKUMA__KUMA__URL = "http://127.0.0.1:${toString cfg.port}";
            AUTOKUMA__STATIC_MONITORS = "${monitorsDir}";
            AUTOKUMA__DOCKER__ENABLED = "false";
            AUTOKUMA__FILES__FOLLOW_SYMLINKS = "true";
            AUTOKUMA__DATA_PATH = "/var/lib/autokuma";
            RUST_LOG = "autokuma=info";
          };
          serviceConfig = {
            Type = "simple";
            ExecStart = "${pkgs.autokuma}/bin/autokuma";
            EnvironmentFile = cfg.credentialsFile;
            DynamicUser = true;
            StateDirectory = "autokuma";
            Restart = "on-failure";
            RestartSec = "10s";
            LogRateLimitIntervalSec = 0;
          };
        };

        # Monitor Uptime Kuma itself.
        my.uptime-kuma.monitors.uptime-kuma.port = cfg.port;
      }
      (lib.optionalAttrs (options ? my && options.my ? caddy) {
        my.caddy.services.${cfg.subdomain}.port = cfg.port;
      })
      (lib.optionalAttrs (options ? my && options.my ? homepage) {
        my.homepage.services."Uptime Kuma" = {
          icon = "uptime-kuma.png";
          href = "https://${cfg.subdomain}.${cfg.domain}";
          description = "Service monitoring";
          ping = "http://127.0.0.1:${toString cfg.port}";
        };
      })
    ]
  );
}
