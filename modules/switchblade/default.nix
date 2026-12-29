# Switchblade native keyboard launcher (https://github.com/anomalyco/switchblade).
#
# Installs the pinned Switchblade package (packages/switchblade), registers
# Switchblade.app as a macOS login item (or systemd user service on Linux),
# applies declarative settings via `switchblade ctl config set`, and optionally
# materializes a generated `pass-copy` Tier 0 extension manifest as a regular
# file under `~/.config/switchblade/extensions/pass-copy/switchblade.toml`
# (Switchblade opens extension manifests with O_NOFOLLOW and refuses symlinks).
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

  appPath = "${config.my.homeDirectory}/Applications/Home Manager Apps/Switchblade.app";
  switchbladeBin = lib.getExe cfg.package;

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

    startAtLogin = lib.mkOption {
      type = lib.types.bool;
      default = isDarwin;
      description = "Register Switchblade.app as a macOS login item.";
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

  config = lib.mkIf cfg.enable {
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
                ${lib.optionalString (isDarwin && cfg.startAtLogin) ''
                  sb_status=$(${lib.escapeShellArg switchbladeBin} ctl status 2>/dev/null || true)
                  sb_running=$(${lib.escapeShellArg (lib.getExe pkgs.jq)} -r '.data.running // false' <<<"$sb_status" 2>/dev/null || echo false)
                  sb_version=$(${lib.escapeShellArg (lib.getExe pkgs.jq)} -r '.data.version // ""' <<<"$sb_status" 2>/dev/null || true)
                  if [ "$sb_running" = "true" ] && [ "$sb_version" != ${lib.escapeShellArg cfg.package.version} ]; then
                    ${lib.escapeShellArg switchbladeBin} ctl quit >/dev/null 2>&1 || true
                    sleep 1
                    sb_running=false
                  fi
                  if [ "$sb_running" != "true" ] && [ -d ${lib.escapeShellArg appPath} ]; then
                    /usr/bin/open -g -a ${lib.escapeShellArg appPath} || true
                  fi
                ''}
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

    environment.loginItems.items = lib.mkIf (
      isDarwin && cfg.startAtLogin && options ? environment.loginItems.items
    ) (lib.mkAfter [ appPath ]);
  };
}
