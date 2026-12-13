{
  config,
  options,
  lib,
  ...
}:
let
  cfg = config.my.scrutiny;
in
{
  options.my.scrutiny = {
    hub = {
      enable = lib.mkEnableOption "Scrutiny disk health monitoring hub";

      port = lib.mkOption {
        type = lib.types.port;
        default = 8080;
        description = "Port for the Scrutiny web UI and collector API.";
      };

      openFirewall = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Bind 0.0.0.0 and open firewall (needed when Caddy or remote collectors connect over LAN).";
      };

      domain = lib.mkOption {
        type = lib.types.str;
        default = "yuanw.me";
        description = "Base domain used for the Homepage link.";
      };

      subdomain = lib.mkOption {
        type = lib.types.str;
        default = "scrutiny";
        description = "Subdomain for the Scrutiny web UI.";
      };
    };

    collector = {
      enable = lib.mkEnableOption "Scrutiny SMART metrics collector";

      endpoint = lib.mkOption {
        type = lib.types.str;
        default =
          if cfg.hub.enable then "http://127.0.0.1:${toString cfg.hub.port}" else "http://silver.lan:8080";
        description = "Scrutiny hub API endpoint to report SMART metrics to.";
      };

      schedule = lib.mkOption {
        type = lib.types.str;
        default = "daily";
        description = "How often to run the collector in systemd calendar format.";
      };

      hostId = lib.mkOption {
        type = lib.types.str;
        default = config.networking.hostName;
        defaultText = lib.literalExpression "config.networking.hostName";
        description = "Host ID for labelling disks in Scrutiny.";
      };
    };
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.hub.enable (
      lib.mkMerge [
        {
          services.scrutiny = {
            enable = true;
            openFirewall = cfg.hub.openFirewall;
            settings.web.listen = {
              host = if cfg.hub.openFirewall then "0.0.0.0" else "127.0.0.1";
              port = cfg.hub.port;
            };
          };
        }
        (lib.optionalAttrs (options ? my && options.my ? caddy) {
          my.caddy.services.${cfg.hub.subdomain}.port = cfg.hub.port;
        })
        (lib.optionalAttrs (options ? my && options.my ? homepage) {
          my.homepage.services.Scrutiny = {
            icon = "scrutiny.png";
            href = "https://${cfg.hub.subdomain}.${cfg.hub.domain}";
            description = "SMART disk health monitoring";
            ping = "http://127.0.0.1:${toString cfg.hub.port}";
          };
        })
        (lib.optionalAttrs (options ? my && options.my ? uptime-kuma) {
          my.uptime-kuma.monitors.scrutiny.port = cfg.hub.port;
        })
      ]
    ))

    (lib.mkIf (cfg.hub.enable || cfg.collector.enable) {
      services.scrutiny.collector.enable = cfg.collector.enable;
    })

    (lib.mkIf cfg.collector.enable {
      services.scrutiny.collector = {
        schedule = cfg.collector.schedule;
        settings = {
          host.id = cfg.collector.hostId;
          api.endpoint = cfg.collector.endpoint;
        };
      };
    })
  ];
}
