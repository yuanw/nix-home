{
  config,
  lib,
  ...
}:
let
  cfg = config.my.caddy;
in
{
  options.my.caddy = {
    enable = lib.mkEnableOption "Caddy reverse proxy";

    domain = lib.mkOption {
      type = lib.types.str;
      default = "yuanw.me";
      description = "Base domain for Caddy virtual hosts and HTTP-to-HTTPS redirect.";
    };

    useACMEHost = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = cfg.domain;
      defaultText = lib.literalExpression "config.my.caddy.domain";
      description = "ACME host cert to attach to generated virtual hosts (null to omit).";
    };

    services = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule {
          options = {
            host = lib.mkOption {
              type = lib.types.str;
              default = "localhost";
              description = "Backend host or IP the service listens on.";
            };

            port = lib.mkOption {
              type = lib.types.nullOr lib.types.port;
              default = null;
              description = "Backend TCP port (null omits the port, e.g. default port 80/443).";
            };

            backendProtocol = lib.mkOption {
              type = lib.types.enum [
                "http"
                "https"
              ];
              default = "http";
              description = "Protocol the backend service speaks.";
            };

            extraConfig = lib.mkOption {
              type = lib.types.lines;
              default = "";
              description = "Extra Caddyfile directives prepended before reverse_proxy.";
            };

            proxyExtraConfig = lib.mkOption {
              type = lib.types.lines;
              default = "";
              description = "Extra Caddyfile directives inside the reverse_proxy block.";
            };
          };
        }
      );
      default = { };
      description = "Subdomain-to-backend reverse proxy entries, merged across modules.";
    };
  };

  config = lib.mkIf cfg.enable {
    networking.firewall.allowedTCPPorts = [
      80
      443
    ];

    services.caddy =
      let
        mkVhost =
          name: svc:
          let
            upstream =
              "${svc.backendProtocol}://${svc.host}"
              + lib.optionalString (svc.port != null) ":${toString svc.port}";
            proxyBody =
              lib.optionalString (svc.backendProtocol == "https") ''
                transport http {
                  tls_insecure_skip_verify
                }
              ''
              + lib.optionalString (svc.proxyExtraConfig != "") "${lib.removeSuffix "\n" svc.proxyExtraConfig}\n";
          in
          lib.nameValuePair "${name}.${cfg.domain}" (
            lib.optionalAttrs (cfg.useACMEHost != null) {
              useACMEHost = cfg.useACMEHost;
            }
            // {
              extraConfig =
                lib.optionalString (svc.extraConfig != "") "${svc.extraConfig}\n"
                + (
                  if proxyBody != "" then
                    ''
                      reverse_proxy ${upstream} {
                      ${proxyBody}}
                    ''
                  else
                    ''
                      reverse_proxy ${upstream}
                    ''
                );
            }
          );
      in
      {
        enable = true;
        globalConfig = ''
          auto_https off
          # Disable HTTP/3 (QUIC): Firefox coalesces *.yuanw.me over h3 and
          # fails WebSocket upgrades (code 1006) to HTTP/1.1 backends like Cockpit.
          servers {
            protocols h1 h2
          }
        '';
        virtualHosts = lib.mkMerge [
          {
            "http://*.${cfg.domain}" = {
              extraConfig = ''
                redir https://{host}{uri}
              '';
            };
          }
          (lib.mapAttrs' mkVhost cfg.services)
        ];
      };
  };
}
