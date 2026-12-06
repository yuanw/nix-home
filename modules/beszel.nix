{
  config,
  options,
  lib,
  ...
}:
let
  cfg = config.my.beszel;
in
{
  options.my.beszel = {
    hub = {
      enable = lib.mkEnableOption "Beszel monitoring hub";

      port = lib.mkOption {
        type = lib.types.port;
        default = 8090;
        description = "Port for the Beszel hub web UI.";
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
        default = "beszel";
        description = "Subdomain for the Beszel hub web UI.";
      };
    };

    agent = {
      enable = lib.mkEnableOption "Beszel monitoring agent";

      port = lib.mkOption {
        type = lib.types.port;
        default = 45876;
        description = "TCP port the Beszel agent listens on.";
      };

      openFirewall = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Open firewall port globally for the agent (keep false on routers; scope to LAN instead).";
      };

      publicKey = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMMGwpXriL/W7Wq602pWSdU0KdxjBGZbpipV/n++vdvC";
        description = "Beszel hub SSH public key (silver) authorized to poll this agent.";
      };

      extraEnvironment = lib.mkOption {
        type = lib.types.attrsOf lib.types.str;
        default = { };
        description = "Additional environment variables for beszel-agent (e.g. EXTRA_FILESYSTEMS).";
      };
    };
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.hub.enable (
      lib.mkMerge [
        {
          services.beszel.hub = {
            enable = true;
            host = if cfg.hub.openFirewall then "0.0.0.0" else "127.0.0.1";
            port = cfg.hub.port;
          };

          networking.firewall.allowedTCPPorts = lib.mkIf cfg.hub.openFirewall [ cfg.hub.port ];
        }
        (lib.optionalAttrs (options ? my && options.my ? caddy) {
          my.caddy.services.${cfg.hub.subdomain}.port = cfg.hub.port;
        })
        (lib.optionalAttrs (options ? my && options.my ? homepage) {
          my.homepage.services.Beszel = {
            icon = "beszel.png";
            href = "https://${cfg.hub.subdomain}.${cfg.hub.domain}";
            description = "Host resource monitoring";
            ping = "http://127.0.0.1:${toString cfg.hub.port}";
          };
        })
        (lib.optionalAttrs (options ? my && options.my ? uptime-kuma) {
          my.uptime-kuma.monitors.beszel.port = cfg.hub.port;
        })
      ]
    ))

    (lib.mkIf (cfg.agent.enable && cfg.agent.publicKey != null) {
      services.beszel.agent = {
        enable = true;
        openFirewall = cfg.agent.openFirewall;
        environment = {
          LISTEN = toString cfg.agent.port;
          KEY = cfg.agent.publicKey;
        }
        // cfg.agent.extraEnvironment;
      };

      # nixpkgs sets DeviceAllow=/dev/zfs rw alongside PrivateDevices=true, which
      # hides /dev/zfs inside the unit's mount namespace. Bind it in on ZFS hosts
      # so beszel-agent can query zpool/zfs directly.
      systemd.services.beszel-agent.serviceConfig.BindPaths = lib.mkIf (config.boot.zfs.enabled or false
      ) [ "/dev/zfs" ];
    })
  ];
}
