# Switchblade native keyboard launcher (https://github.com/anomalyco/switchblade).
#
# Installs the pinned Switchblade package (packages/switchblade), runs
# `switchblade --background` as a launchd user agent on macOS (or a systemd
# user service on Linux), applies declarative settings via
# `switchblade ctl config set`, and optionally materializes a generated
# `pass-copy` Tier 0 extension manifest as a regular file under
# `~/.config/switchblade/extensions/pass-copy/switchblade.toml` (Switchblade
# opens extension manifests with O_NOFOLLOW and refuses symlinks).
{
  config,
  options,
  lib,
  pkgs,
  ...
}:
let
  inherit (pkgs.stdenv.hostPlatform) isDarwin isLinux;
  cfg = config.modules.switchblade;

  switchbladeBin = lib.getExe cfg.package;
  darwinExecutable = "${cfg.package}/Applications/Switchblade.app/Contents/MacOS/switchblade";

  settingValueType =
    with lib.types;
    oneOf [
      str
      int
      float
      bool
      (listOf str)
    ];

  formatSettingValue =
    value:
    if builtins.isBool value then
      (if value then "true" else "false")
    else if builtins.isList value then
      builtins.toJSON value
    else
      toString value;

  passCopyWrapper = pkgs.writeShellScript "switchblade-pass-copy" ''
    set -euo pipefail
    export PATH="$PATH:/usr/bin:/bin:/usr/sbin:/sbin"
    ${lib.optionalString (cfg.passExtension.passwordStoreDir != null) ''
      export PASSWORD_STORE_DIR=${lib.escapeShellArg cfg.passExtension.passwordStoreDir}
    ''}
    exec ${lib.escapeShellArg (lib.getExe cfg.passExtension.passPackage)} -c "$1"
  '';

  passCopyGen = pkgs.writeShellScriptBin "switchblade-gen-pass-copy" ''
    set -euo pipefail
    exec ${lib.escapeShellArg (lib.getExe pkgs.python3)} \
      ${lib.escapeShellArg ./gen-pass-copy.py} \
      ${lib.escapeShellArg (toString passCopyWrapper)} \
      "$0" \
      ${
        lib.escapeShellArg (
          if cfg.passExtension.passwordStoreDir != null then cfg.passExtension.passwordStoreDir else ""
        )
      } \
      "''${1:-}"
  '';

  applySettingsScript = lib.concatStringsSep "\n" (
    lib.mapAttrsToList (key: value: ''
      ${lib.escapeShellArg switchbladeBin} ctl config set \
        ${lib.escapeShellArg key} \
        ${lib.escapeShellArg (formatSettingValue value)}
    '') cfg.settings
  );
in
{
  options.modules.switchblade = {
    enable = lib.mkEnableOption "Switchblade native keyboard launcher";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.switchblade;
      defaultText = lib.literalExpression "pkgs.switchblade";
      description = ''
        Switchblade package to install. Defaults to the pinned derivation in
        `packages/switchblade`.
      '';
    };

    passExtension = {
      enable = lib.mkEnableOption ''
        generated pass-copy Switchblade extension pack (scans ~/.password-store
        and writes one root-searchable command per entry calling `pass -c`)
      '';

      passwordStoreDir = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = ''
          Override password store directory (defaults to `$PASSWORD_STORE_DIR`
          or `~/.password-store`).
        '';
      };

      passPackage = lib.mkOption {
        type = lib.types.package;
        default = pkgs.pass;
        defaultText = lib.literalExpression "pkgs.pass";
        description = "GNU pass package invoked by the generated pass-copy commands.";
      };
    };

    launchd = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = isDarwin;
        description = "Run `switchblade --background` as a launchd user agent on macOS.";
      };

      autoStart = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Start the Switchblade launchd agent automatically at login on macOS.";
      };
    };

    systemd = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = isLinux;
        description = "Run `switchblade --background` as a systemd user service on Linux.";
      };

      target = lib.mkOption {
        type = lib.types.str;
        default = "graphical-session.target";
        description = "Systemd user target that wants and orders the Switchblade daemon.";
      };
    };

    settings = lib.mkOption {
      type = lib.types.attrsOf settingValueType;
      default = { };
      example = lib.literalExpression ''
        {
          summon_hotkey = "cmd+space";
          auto_updates = false;
        }
      '';
      description = ''
        Declarative Switchblade settings applied via `switchblade ctl config set`
        during Home Manager activation. Run `switchblade ctl config list` for
        all supported keys and types.
      '';
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        modules.switchblade.settings = {
          # Updates come through packages/switchblade/sources.json, not self-update.
          auto_updates = lib.mkDefault false;
        };

        home-manager.users.${config.my.username} =
          hm@{ ... }:
          {
            home.packages = [
              cfg.package
            ]
            ++ lib.optional cfg.passExtension.enable passCopyGen;

            home.activation.switchbladeConfig =
              hm.config.lib.dag.entryAfter (if isDarwin then [ "copyApps" ] else [ "writeBoundary" ])
                ''
                  if [ -z "''${DRY_RUN:-}" ]; then
                    ${lib.optionalString cfg.passExtension.enable ''
                      ${lib.escapeShellArg (lib.getExe passCopyGen)}
                    ''}
                    ${applySettingsScript}
                  fi
                '';

            systemd.user.services.switchblade = lib.mkIf (isLinux && cfg.systemd.enable) {
              Unit = {
                Description = "Switchblade keyboard launcher";
                PartOf = [ cfg.systemd.target ];
                After = [ cfg.systemd.target ];
              };
              Service = {
                ExecStart = "${switchbladeBin} --background";
                Restart = "on-failure";
                RestartSec = 2;
              };
              Install = {
                WantedBy = [ cfg.systemd.target ];
              };
            };
          };
      }

      (lib.optionalAttrs (options ? launchd) {
        launchd.user.agents.switchblade = lib.mkIf (isDarwin && cfg.launchd.enable) {
          serviceConfig = {
            ProgramArguments = [
              darwinExecutable
              "--background"
            ];
            RunAtLoad = cfg.launchd.autoStart;
            KeepAlive = true;
            ProcessType = "Interactive";
            StandardOutPath = "/tmp/switchblade.log";
            StandardErrorPath = "/tmp/switchblade.err.log";
          };
        };
      })
    ]
  );
}
