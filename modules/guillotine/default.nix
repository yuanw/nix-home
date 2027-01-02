# modules/guillotine/default.nix
#
# Unified macOS desktop daemon written in Blood: replaces skhd, neru,
# Switchblade, and OmniWM/shell under one CGEventTap and one config.
#
# Configuration is authored in typed Dhall (`schema.dhall` + `config.dhall`)
# and compiled at Nix build time with `dhall-to-toml` into
# `~/.config/guillotine/config.toml`.
{
  config,
  inputs,
  inputs',
  lib,
  pkgs,
  ...
}:

with lib;
let
  cfg = config.modules.guillotine;
  username = config.my.username;
  pkg = inputs'.guillotine.packages.default;
  configFile = "${config.my.homeDirectory}/.config/guillotine/config.toml";

  signedApp = "/Applications/Nix Apps/Guillotine.app";
  executable =
    if cfg.signingIdentity != "" then
      "${signedApp}/Contents/MacOS/guillotine"
    else
      "${pkg}/Applications/Guillotine.app/Contents/MacOS/guillotine";

  defaultBrowserCmd = config.modules.browsers.darwinLaunchCmd;
  rexApp = "~/Applications/Home\\ Manager\\ Apps/Rex.app";

  dhallStr = s: builtins.toJSON s;
  dhallBool = b: if b then "True" else "False";

  dhallMapEntries =
    entries:
    if entries == [ ] then
      "([] : List { mapKey : Text, mapValue : Text })"
    else
      "[ "
      + lib.concatStringsSep ", " (
        map (e: "{ mapKey = ${dhallStr e.name}, mapValue = ${dhallStr e.value} }") entries
      )
      + " ]";

  workspaceHotkeyList = lib.concatMap (
    n:
    let
      s = toString n;
    in
    [
      {
        name = "Cmd+${s}";
        value = "wm:switch-workspace ${s}";
      }
      {
        name = "Shift+Cmd+${s}";
        value = "wm:move-to-workspace ${s}";
      }
      {
        name = "Ctrl+Cmd+${s}";
        value = "wm:move-to-workspace-and-follow ${s}";
      }
    ]
  ) (builtins.genList (i: i + 1) cfg.wm.workspaces);

  extraHotkeyList = lib.mapAttrsToList (name: value: { inherit name value; }) cfg.extraHotkeys;
  workspaceMonitorList = lib.mapAttrsToList (name: value: {
    inherit name value;
  }) cfg.wm.workspaceMonitors;

  envDhall = pkgs.writeText "guillotine-env.dhall" ''
    { wmEnabled = ${dhallBool cfg.wm.enable}
    , launcherEnabled = ${dhallBool cfg.launcher.enable}
    , summonHotkey = ${dhallStr cfg.launcher.summonHotkey}
    , defaultBrowserCmd = ${dhallStr defaultBrowserCmd}
    , rexApp = ${dhallStr rexApp}
    , workspaceHotkeys = ${dhallMapEntries workspaceHotkeyList}
    , extraHotkeys = ${dhallMapEntries extraHotkeyList}
    , barEnabled = ${dhallBool cfg.shell.bar.enable}
    , barPosition = ${dhallStr cfg.shell.bar.position}
    , barHeight = ${toString cfg.shell.bar.height}
    , barWidth = ${toString cfg.shell.bar.width}
    , passBin = ${dhallStr (lib.getExe cfg.launcher.passPackage)}
    , passwordStoreDir = ${dhallStr cfg.launcher.passwordStoreDir}
    , workspaceMonitors = ${dhallMapEntries workspaceMonitorList}
    }
  '';

  compiledConfigToml =
    pkgs.runCommand "guillotine-config.toml"
      {
        nativeBuildInputs = [ pkgs.haskellPackages.dhall-toml ];
      }
      ''
        export XDG_CACHE_HOME="$TMPDIR/cache"
        mkdir -p work "$XDG_CACHE_HOME"
        cp ${inputs.guillotine}/config/schema.dhall work/schema.dhall
        cp ${./config.dhall} work/config.dhall
        cp ${envDhall} work/env.dhall
        cat > work/eval.dhall <<'EOF'
        (./config.dhall) (./env.dhall)
        EOF
        dhall-to-toml --file work/eval.dhall --output "$out"
      '';
in
{
  options.modules.guillotine = {
    enable = mkEnableOption "Guillotine unified macOS hotkey, pointer, WM, shell, and launcher daemon (Dhall-configured)";

    wm = {
      enable = mkEnableOption "Guillotine tiling WM, desktop shell, and skhd-compatible hotkeys (replaces OmniWM + skhd)";

      workspaces = mkOption {
        type = types.ints.positive;
        default = 9;
        description = "Number of workspaces (1..N) to bind Cmd+N / Shift+Cmd+N / Ctrl+Cmd+N hotkeys for.";
      };

      workspaceMonitors = mkOption {
        type = types.attrsOf types.str;
        default = { };
        example = {
          "1" = "BenQ RD280U";
          "4" = "LG HDR 4K";
        };
        description = "Pin workspace names to specific display names so each monitor tiles its own workspaces independently.";
      };
    };

    launcher = {
      enable = mkEnableOption "Guillotine native keyboard launcher (replaces Switchblade)";

      summonHotkey = mkOption {
        type = types.str;
        default = "Cmd+Space";
        description = "Global hotkey chord to toggle the Guillotine launcher palette.";
      };

      passPackage = mkOption {
        type = types.package;
        default = pkgs.pass.override { gnupg = pkgs.gnupg_25_experimental; };
        defaultText = literalExpression "pkgs.pass.override { gnupg = pkgs.gnupg_25_experimental; }";
        description = "GNU pass package invoked by Guillotine's built-in Pass Copy launcher provider.";
      };

      passwordStoreDir = mkOption {
        type = types.str;
        default = "";
        description = "Override password store directory (empty = $PASSWORD_STORE_DIR or ~/.password-store).";
      };
    };

    shell = {
      bar = {
        enable = mkOption {
          type = types.bool;
          default = true;
          description = "Show Guillotine's desktop status bar.";
        };

        position = mkOption {
          type = types.enum [
            "top"
            "bottom"
            "left"
            "right"
          ];
          default = "right";
          description = "Screen edge where the status bar docks (top, bottom, left, or right).";
        };

        height = mkOption {
          type = types.ints.positive;
          default = 32;
          description = "Bar height in pixels when docked at top or bottom.";
        };

        width = mkOption {
          type = types.ints.positive;
          default = 52;
          description = "Bar width in pixels when docked at left or right.";
        };
      };
    };

    extraHotkeys = mkOption {
      type = types.attrsOf types.str;
      default = { };
      description = "Additional `[hotkeys]` entries merged into the Dhall-compiled Guillotine config.";
    };

    signingIdentity = mkOption {
      type = types.str;
      default = "Nix Self-Signed Codesign";
      description = ''
        Codesigning identity used to re-sign Guillotine.app so that its designated
        requirement is bound to a certificate instead of a cdhash. Set to ""
        to install Guillotine unsigned-and-adhoc. Create once with: just neru-selfsign-cert
      '';
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = !(config.modules.neru.enable or false);
        message = "modules.guillotine and modules.neru cannot both be enabled.";
      }
      {
        assertion = !cfg.wm.enable || !(config.modules.wm.omniwm.enable or false);
        message = "modules.guillotine.wm.enable and modules.wm.omniwm.enable cannot both be enabled.";
      }
      {
        assertion = !cfg.wm.enable || !(config.modules.wm.yabai.enable or false);
        message = "modules.guillotine.wm.enable and modules.wm.yabai.enable cannot both be enabled.";
      }
      {
        assertion = !cfg.wm.enable || !(config.services.skhd.enable or false);
        message = "modules.guillotine.wm.enable replaces skhd; disable services.skhd.";
      }
      {
        assertion = !cfg.launcher.enable || !(config.modules.switchblade.enable or false);
        message = "modules.guillotine.launcher.enable replaces Switchblade; disable modules.switchblade.";
      }
    ];

    environment.systemPackages = [ pkg ];

    system.activationScripts.postActivation.text = mkAfter (
      let
        replacedAgents =
          lib.optionals cfg.wm.enable [
            "org.nixos.omniwm"
            "org.nixos.omniwm-display-sync"
            "org.nixos.omniwm-github-inbox"
            "org.nixos.skhd"
            "org.nixos.skhd-watchdog"
          ]
          ++ lib.optionals cfg.launcher.enable [
            "org.nixos.switchblade"
            "org.nixos.switchblade-pass-helper"
          ];
      in
      lib.optionalString (replacedAgents != [ ]) ''
        uid="$(id -u '${username}')"
        for agent in ${lib.concatStringsSep " " replacedAgents}; do
          launchctl bootout "gui/$uid/$agent" 2>/dev/null || true
          rm -f "${config.my.homeDirectory}/Library/LaunchAgents/$agent.plist"
        done
      ''
      + lib.optionalString (cfg.signingIdentity != "") ''
        echo "re-signing Guillotine.app for a stable Accessibility grant..."
        KC=/Library/Keychains/nix-selfsign.keychain-db
        APP='${signedApp}'
        security list-keychains -d system -s "$KC" /Library/Keychains/System.keychain
        security list-keychains -s "$KC" /Library/Keychains/System.keychain
        if ! security find-identity -v -p codesigning | grep -qF '${cfg.signingIdentity}'; then
          echo "ERROR: codesigning identity '${cfg.signingIdentity}' not found in $KC" >&2
          echo "       run 'just neru-selfsign-cert', or set modules.guillotine.signingIdentity to \"\"" >&2
          exit 1
        fi
        security unlock-keychain -p "" "$KC"
        chmod -R u+w "$APP"
        codesign --force --deep --sign '${cfg.signingIdentity}' \
          --entitlements "$APP/Contents/Resources/Guillotine.entitlements" \
          --options runtime --timestamp=none "$APP"
        codesign --verify --verbose=2 "$APP"
        uid="$(id -u '${username}')"
        launchctl kickstart -k "gui/$uid/org.nixos.guillotine" || true
      ''
    );

    launchd.user.agents.guillotine = {
      serviceConfig = {
        ProgramArguments = [
          executable
          "launch"
          "--config"
          configFile
        ];
        EnvironmentVariables = {
          PATH = lib.concatStringsSep ":" [
            "/etc/profiles/per-user/${username}/bin"
            "/run/current-system/sw/bin"
            "${pkgs.coreutils}/bin"
            "/usr/bin"
            "/bin"
            "/usr/sbin"
            "/sbin"
          ];
        };
        RunAtLoad = true;
        KeepAlive = true;
        ProcessType = "Interactive";
        StandardOutPath = "/tmp/guillotine.log";
        StandardErrorPath = "/tmp/guillotine.err.log";
      };
    };

    home-manager.users.${username} = {
      xdg.configFile."guillotine/config.toml".source = compiledConfigToml;
    };
  };
}
