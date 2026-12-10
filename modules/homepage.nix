{
  config,
  options,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.my.homepage;
in
{
  options.my.homepage = {
    enable = lib.mkEnableOption "Homepage dashboard";

    port = lib.mkOption {
      type = lib.types.port;
      default = 8082;
      description = "Port for the Homepage dashboard.";
    };

    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Open firewall for Homepage (needed when Caddy runs on another host).";
    };

    domain = lib.mkOption {
      type = lib.types.str;
      default = "yuanw.me";
      description = "Base domain used for the dashboard title and allowedHosts.";
    };

    subdomain = lib.mkOption {
      type = lib.types.str;
      default = "homepage";
      description = "Subdomain for the Homepage dashboard.";
    };

    allowedHosts = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [
        "${cfg.subdomain}.${cfg.domain}"
        "${config.networking.hostName}.lan:${toString cfg.port}"
        "${config.networking.hostName}:${toString cfg.port}"
        "localhost:${toString cfg.port}"
        "127.0.0.1:${toString cfg.port}"
      ];
      description = "Host headers accepted by Homepage (joined into HOMEPAGE_ALLOWED_HOSTS).";
    };

    disks = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ "/" ];
      description = "Mount points whose usage is shown in the resources widget.";
    };

    environmentFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      example = "/run/agenix/homepage-secrets";
      description = "EnvironmentFile with HOMEPAGE_VAR_* secrets for service widgets.";
    };

    services = lib.mkOption {
      type = with lib.types; attrsOf (lazyAttrsOf anything);
      default = { };
      description = ''
        Per-service Homepage widget definitions, keyed by the display name used
        in the dashboard layout. Other modules contribute to this attrset;
        `my.homepage.layout` controls ordering and grouping.
      '';
    };

    layout = lib.mkOption {
      type = with lib.types; listOf (lazyAttrsOf anything);
      description = ''
        Dashboard layout as an ordered list of groups (and optionally nested
        sub-groups via `groups`). Each leaf group lists service display names in
        `widgets`, matched against `my.homepage.services`. Other attributes are
        passed through to Homepage's `settings.layout`.
      '';
      default = [
        {
          name = "Media";
          style = "row";
          columns = 2;
          groups = [
            {
              name = "Servers";
              header = false;
              style = "column";
              columns = 1;
              widgets = [ "Jellyfin" ];
            }
            {
              name = "Arr Stack";
              header = false;
              style = "row";
              columns = 2;
              widgets = [
                "Sonarr"
                "Radarr"
                "Prowlarr"
                "qBittorrent"
                "SABnzbd"
              ];
            }
          ];
        }
        {
          name = "Home & Apps";
          style = "row";
          columns = 2;
          widgets = [
            "Home Assistant"
            "HealthSave"
          ];
        }
        {
          name = "Infrastructure";
          style = "row";
          columns = 3;
          widgets = [
            "Beszel"
            "Uptime Kuma"
            "Grafana"
            "Cockpit"
            "Harmonia"
            "DGX Spark Cockpit"
            "TensorFold"
            "AdGuard Home"
            "OpenWrt"
          ];
        }
        {
          name = "Hosts";
          style = "row";
          columns = 1;
          widgets = [
            "Silver"
            "Misfit"
            "Mono Gateway"
            "DGX Spark"
          ];
        }
      ];
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        services.homepage-dashboard = {
          enable = true;
          # Beszel/PocketBase returns HTTP 401 when the cached _superusers JWT
          # expires (24h TTL), but Homepage 2.8.0 only re-authenticates on 400/403.
          package = pkgs.homepage-dashboard.overrideAttrs (old: {
            postPatch = (old.postPatch or "") + ''
              substituteInPlace src/widgets/beszel/proxy.js \
                --replace-fail 'const badRequest = [400, 403].includes(status);' \
                               'const badRequest = [400, 401, 403].includes(status);'
            '';
          });
          listenPort = cfg.port;
          openFirewall = cfg.openFirewall;
          allowedHosts = lib.concatStringsSep "," cfg.allowedHosts;
          environmentFile = lib.mkIf (cfg.environmentFile != null) cfg.environmentFile;

          settings = {
            title = "Home: ${cfg.domain}";
            showStats = true;
            headerStyle = "boxedWidgets";
            statusStyle = "dot";
            disableIndexing = true;
            useEqualHeights = true;

            quicklaunch = {
              showSearchSuggestions = true;
              hideVisitURL = true;
              provider = "duckduckgo";
              mobileButtonPosition = "bottom-right";
            };

            layout =
              let
                toLayoutAttrs =
                  list:
                  lib.listToAttrs (
                    map (
                      item:
                      let
                        cleaned = removeAttrs item [
                          "name"
                          "widgets"
                          "groups"
                        ];
                        nested = if item ? groups then toLayoutAttrs item.groups else { };
                      in
                      {
                        name = item.name;
                        value = cleaned // nested;
                      }
                    ) list
                  );
              in
              toLayoutAttrs cfg.layout;
          };

          widgets = [
            {
              greeting = {
                text_size = "xl";
                text = cfg.domain;
              };
            }
            {
              datetime = {
                text_size = "lg";
                format = {
                  dateStyle = "long";
                  timeStyle = "short";
                  hour12 = true;
                };
              };
            }
            {
              resources = {
                cpu = true;
                memory = true;
                cputemp = true;
                uptime = true;
                units = "metric";
                disk = cfg.disks;
              };
            }
          ];

          services =
            let
              svc =
                name:
                lib.optional (cfg.services ? ${name}) {
                  ${name} = cfg.services.${name};
                };

              buildGroup =
                group:
                if group ? groups then
                  lib.filter (g: (builtins.head (builtins.attrValues g)) != [ ]) (
                    map (sub: { ${sub.name} = buildGroup sub; }) group.groups
                  )
                else
                  lib.flatten (map svc (group.widgets or [ ]));
            in
            lib.filter (g: (builtins.head (builtins.attrValues g)) != [ ]) (
              map (group: { ${group.name} = buildGroup group; }) cfg.layout
            );
        };
      }
      (lib.optionalAttrs (options ? my && options.my ? caddy) {
        my.caddy.services.${cfg.subdomain}.port = cfg.port;
      })
      (lib.optionalAttrs (options ? my && options.my ? uptime-kuma) {
        my.uptime-kuma.monitors.homepage.port = cfg.port;
      })
    ]
  );
}
