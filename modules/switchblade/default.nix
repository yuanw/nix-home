# Switchblade native keyboard launcher (https://github.com/anomalyco/switchblade).
#
# Installs the pinned Switchblade package (packages/switchblade), runs
# `switchblade --background` as a launchd user agent on macOS (or a systemd
# user service on Linux), applies declarative settings via
# `switchblade ctl config set`, and optionally installs the `pass-copy`
# schema=2 WebAssembly plugin (single top-level "Pass Copy" entry with a
# searchable List view backed by a local 127.0.0.1 loopback helper).
#
# The pass-copy guest is built with Blood (blood-nix `blood_0_0_30`) from
# `pass-copy-wasm/`; extension files are materialized as regular files under
# `~/.config/switchblade/extensions/pass-copy/` because Switchblade opens
# extension manifests and `.wasm` modules with O_NOFOLLOW and refuses symlinks.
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

  passCopyPlugin = import ./pass-copy-wasm {
    inherit lib pkgs;
    helperPort = cfg.passExtension.helperPort;
  };

  passHelper = pkgs.writeShellScriptBin "switchblade-pass-helper" ''
    set -euo pipefail
    exec ${lib.escapeShellArg (lib.getExe pkgs.python3)} \
      ${lib.escapeShellArg ./pass-helper.py} \
      ${lib.escapeShellArg (toString cfg.passExtension.helperPort)} \
      ${lib.escapeShellArg (lib.getExe cfg.passExtension.passPackage)} \
      ${lib.escapeShellArg (
        if cfg.passExtension.passwordStoreDir != null then cfg.passExtension.passwordStoreDir else ""
      )}
  '';

  installPassPluginScript = ''
    ext_dir="$HOME/.config/switchblade/extensions/pass-copy"
    if [ -L "$ext_dir" ]; then rm -f "$ext_dir"; fi
    mkdir -p "$ext_dir"
    for f in switchblade.toml plugin.wasm; do
      if [ -L "$ext_dir/$f" ]; then rm -f "$ext_dir/$f"; fi
      install -m 0644 "${passCopyPlugin}/$f" "$ext_dir/$f.tmp.$$"
      mv -f "$ext_dir/$f.tmp.$$" "$ext_dir/$f"
    done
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
        pass-copy Switchblade schema=2 WebAssembly plugin (single top-level
        "Pass Copy" entry with a searchable list view backed by a local
        127.0.0.1 helper running `pass -c`)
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
        default = pkgs.pass.override { gnupg = pkgs.gnupg_25_experimental; };
        defaultText = lib.literalExpression "pkgs.pass.override { gnupg = pkgs.gnupg_25_experimental; }";
        description = "GNU pass package invoked by the local pass helper.";
      };

      helperPort = lib.mkOption {
        type = lib.types.port;
        default = 18423;
        description = "Loopback TCP port (127.0.0.1) used by the local pass helper.";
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
            ++ lib.optional cfg.passExtension.enable passHelper;

            home.activation.switchbladeConfig =
              hm.config.lib.dag.entryAfter (if isDarwin then [ "copyApps" ] else [ "writeBoundary" ])
                ''
                  if [ -z "''${DRY_RUN:-}" ]; then
                    ${lib.optionalString cfg.passExtension.enable installPassPluginScript}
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

            systemd.user.services.switchblade-pass-helper =
              lib.mkIf (isLinux && cfg.systemd.enable && cfg.passExtension.enable)
                {
                  Unit = {
                    Description = "Switchblade pass-copy loopback helper";
                    PartOf = [ cfg.systemd.target ];
                    After = [ cfg.systemd.target ];
                  };
                  Service = {
                    ExecStart = lib.getExe passHelper;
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

        launchd.user.agents.switchblade-pass-helper =
          lib.mkIf (isDarwin && cfg.launchd.enable && cfg.passExtension.enable)
            {
              serviceConfig = {
                ProgramArguments = [
                  (lib.getExe passHelper)
                ];
                RunAtLoad = true;
                KeepAlive = true;
                StandardOutPath = "/tmp/switchblade-pass-helper.log";
                StandardErrorPath = "/tmp/switchblade-pass-helper.err.log";
              };
            };
      })
    ]
  );
}
