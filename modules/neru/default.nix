{
  config,
  inputs',
  lib,
  pkgs,
  ...
}:

with lib;
let
  cfg = config.modules.neru;
  username = config.my.username;
  pkg = inputs'.guillotine.packages.default;
  unified = cfg.wm.enable || cfg.launcher.enable || cfg.extraHotkeys != { };
  configFile =
    if unified then
      "${config.my.homeDirectory}/.config/guillotine/config.toml"
    else
      "${config.my.homeDirectory}/.config/neru/config.toml";

  # Where the signed bundle lives. nix-darwin mirrors /Applications from
  # environment.systemPackages into this directory. Re-signing here keeps the
  # Accessibility grant bound to our self-signed certificate across rebuilds.
  signedApp = "/Applications/Nix Apps/Guillotine.app";
  executable =
    if cfg.signingIdentity != "" then
      "${signedApp}/Contents/MacOS/guillotine"
    else
      "${pkg}/Applications/Guillotine.app/Contents/MacOS/guillotine";

  defaultBrowserCmd = config.modules.browsers.darwinLaunchCmd;
  rexApp = "~/Applications/Home\\ Manager\\ Apps/Rex.app";

  workspaceHotkeys = builtins.listToAttrs (
    lib.concatMap (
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
    ) (builtins.genList (i: i + 1) cfg.wm.workspaces)
  );

  wmHotkeys = {
    # App launcher chords (formerly modules/wm/skhd-launcher.nix)
    "Shift+Ctrl+Alt+E" = "shell:emacsclient -c -a 'emacs'";
    "Shift+Ctrl+Alt+Cmd+E" = "shell:emacsclient --eval \"(emacs-everywhere)\"";
    "Shift+Ctrl+Alt+O" = "shell:org-capture";
    "Shift+Ctrl+Alt+F" = "shell:${defaultBrowserCmd}";
    "Shift+Ctrl+Alt+V" = "shell:osascript -e 'tell application \"Viscosity\" to connect \"work\"'";
    "Shift+Ctrl+Alt+L" = "shell:pmset displaysleepnow";
    "Shift+Ctrl+Alt+H" = "shell:open -a ${rexApp}";
    "Shift+Ctrl+Alt+S" = "shell:screencapture -ic";
    "Shift+Ctrl+Alt+I" = "shell:screencapture -i /tmp/$(date +%s).png";
    "Shift+Ctrl+Alt+C" = "shell:screencapture /tmp/$(date +%s).png";
    "Shift+Ctrl+Alt+R" =
      "shell:launchctl kickstart -k \"gui/$(id -u)/org.nixos.guillotine\" && osascript -e 'display notification \"restarted Guillotine\"'";

    # Window focus & movement (formerly modules/wm/omniwm.nix)
    "Shift+Ctrl+Alt+J" = "wm:focus-window down-or-top";
    "Shift+Ctrl+Alt+K" = "wm:focus-window up-or-bottom";
    "Shift+Alt+H" = "wm:move-column left";
    "Shift+Alt+J" = "wm:move-column down";
    "Shift+Alt+K" = "wm:move-column up";
    "Shift+Alt+L" = "wm:move-column right";
    "Shift+Cmd+H" = "wm:move left";
    "Shift+Cmd+J" = "wm:move down";
    "Shift+Cmd+K" = "wm:move up";
    "Shift+Cmd+L" = "wm:move right";

    # Sizing & layout
    "Shift+Alt+0" = "wm:balance-sizes";
    "Shift+Alt+Up" = "wm:toggle-fullscreen";
    "Shift+Alt+Left" = "wm:cycle-size backward";
    "Shift+Alt+Right" = "wm:cycle-size forward";
    "Shift+Alt+A" = "wm:resize horizontal grow";
    "Shift+Alt+D" = "wm:resize horizontal grow";
    "Shift+Alt+W" = "wm:resize vertical grow";
    "Shift+Alt+S" = "wm:resize vertical grow";
    "Shift+Cmd+A" = "wm:resize horizontal shrink";
    "Shift+Cmd+D" = "wm:resize horizontal shrink";
    "Shift+Cmd+W" = "wm:resize vertical shrink";
    "Shift+Cmd+S" = "wm:resize vertical shrink";
    "Shift+Alt+E" = "wm:toggle-workspace-layout";

    # Workspaces
    "Cmd+Alt+X" = "wm:focus previous";
    "Cmd+Alt+Z" = "wm:switch-workspace prev";
    "Cmd+Alt+C" = "wm:switch-workspace next";

    # Monitors
    "Ctrl+Alt+X" = "wm:focus-monitor last";
    "Ctrl+Alt+Z" = "wm:focus-monitor prev";
    "Ctrl+Alt+C" = "wm:focus-monitor next";
    "Cmd+Alt+Shift+H" = "wm:move-to-monitor left";
    "Cmd+Alt+Shift+J" = "wm:move-to-monitor down";
    "Cmd+Alt+Shift+K" = "wm:move-to-monitor up";
    "Cmd+Alt+Shift+L" = "wm:move-to-monitor right";

    # Float, palette, overview, and desktop shell (bar / quake)
    "Cmd+Alt+Shift+T" = "wm:toggle-focused-window-floating";
    "Cmd+Alt+Shift+P" = "wm:open-command-palette";
    "Cmd+Alt+Shift+O" = "wm:toggle-overview";
    "Cmd+Alt+Shift+B" = "bar:toggle";
    "Alt+Return" = "quake:toggle";
  }
  // workspaceHotkeys;

  launcherHotkeys = {
    "${cfg.launcher.summonHotkey}" = "launcher:toggle";
  };

  mergedHotkeys =
    lib.optionalAttrs cfg.wm.enable wmHotkeys
    // lib.optionalAttrs cfg.launcher.enable launcherHotkeys
    // cfg.extraHotkeys;

  formatTomlString = s: builtins.toJSON s;

  extraHotkeysToml = lib.concatStringsSep "\n" (
    lib.mapAttrsToList (k: v: "${formatTomlString k} = ${formatTomlString v}") mergedHotkeys
  );

  baseConfigToml = builtins.readFile ./config.toml;

  workspaceMonitorsToml = lib.concatStringsSep "\n" (
    lib.mapAttrsToList (k: v: "${formatTomlString k} = ${formatTomlString v}") cfg.wm.workspaceMonitors
  );

  extraSectionsToml = ''

    [shell.bar]
    enabled = ${if cfg.shell.bar.enable then "true" else "false"}
    position = ${formatTomlString cfg.shell.bar.position}
    height = ${toString cfg.shell.bar.height}
    width = ${toString cfg.shell.bar.width}

    [launcher.pass]
    pass_bin = ${formatTomlString (lib.getExe cfg.launcher.passPackage)}
    password_store_dir = ${formatTomlString cfg.launcher.passwordStoreDir}
  ''
  + lib.optionalString (cfg.wm.workspaceMonitors != { }) ''

    [wm.workspace_monitors]
    ${workspaceMonitorsToml}
  '';

  generatedConfigToml =
    (lib.replaceStrings
      [ "[hotkeys]\n" ]
      [
        "[hotkeys]\n${extraHotkeysToml}\n"
      ]
      baseConfigToml
    )
    + extraSectionsToml;

  workspaceSkhdrc = lib.concatStringsSep "\n" (
    builtins.map (n: ''
      cmd - ${n} : wm:switch-workspace ${n}
      shift + cmd - ${n} : wm:move-to-workspace ${n}
      ctrl + cmd - ${n} : wm:move-to-workspace ${n}
    '') (builtins.genList (i: toString (i + 1)) cfg.wm.workspaces)
  );

  generatedSkhdrc = ''
    # Generated by modules/neru/default.nix for Guillotine mod_hotkey
    shift + ctrl + alt - e : emacsclient -c -a 'emacs'
    shift + ctrl + alt + cmd - e : emacsclient --eval "(emacs-everywhere)"
    shift + ctrl + alt - o : org-capture
    shift + ctrl + alt - f : ${defaultBrowserCmd}
    shift + ctrl + alt - v : osascript -e 'tell application "Viscosity" to connect "work"'
    shift + ctrl + alt - l : pmset displaysleepnow
    shift + ctrl + alt - h : open -a ${rexApp}
    shift + ctrl + alt - s : screencapture -ic
    shift + ctrl + alt - i : screencapture -i /tmp/$(date +%s).png
    shift + ctrl + alt - c : screencapture /tmp/$(date +%s).png

    shift + ctrl + alt - j : wm:focus-window down-or-top
    shift + ctrl + alt - k : wm:focus-window up-or-bottom
    shift + alt - h : wm:move-column left
    shift + alt - j : wm:move-column down
    shift + alt - k : wm:move-column up
    shift + alt - l : wm:move-column right
    shift + cmd - h : wm:move left
    shift + cmd - j : wm:move down
    shift + cmd - k : wm:move up
    shift + cmd - l : wm:move right
    shift + alt - 0 : wm:balance-sizes
    shift + alt - up : wm:toggle-fullscreen
    shift + alt - left : wm:cycle-size backward
    shift + alt - right : wm:cycle-size forward
    shift + alt - a : wm:resize horizontal grow
    shift + alt - d : wm:resize horizontal grow
    shift + alt - w : wm:resize vertical grow
    shift + alt - s : wm:resize vertical grow
    shift + cmd - a : wm:resize horizontal shrink
    shift + cmd - d : wm:resize horizontal shrink
    shift + cmd - w : wm:resize vertical shrink
    shift + cmd - s : wm:resize vertical shrink
    shift + alt - e : wm:toggle-workspace-layout
    cmd + alt - x : wm:focus previous
    cmd + alt - z : wm:switch-workspace prev
    cmd + alt - c : wm:switch-workspace next
    ${workspaceSkhdrc}
    ctrl + alt - x : wm:focus-monitor last
    ctrl + alt - z : wm:focus-monitor prev
    ctrl + alt - c : wm:focus-monitor next
    cmd + alt + shift - h : wm:move-to-monitor left
    cmd + alt + shift - j : wm:move-to-monitor down
    cmd + alt + shift - k : wm:move-to-monitor up
    cmd + alt + shift - l : wm:move-to-monitor right
    cmd + alt + shift - t : wm:toggle-focused-window-floating
    cmd + alt + shift - p : wm:open-command-palette
    cmd + alt + shift - o : wm:toggle-overview
  '';
in
{
  options.modules.neru = {
    enable = mkEnableOption "guillotine (unified macOS hotkey, pointer, WM, shell, and launcher daemon)";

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
          default = "top";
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
      description = "Additional `[hotkeys]` entries merged into `~/.config/guillotine/config.toml`.";
    };

    signingIdentity = mkOption {
      type = types.str;
      default = "Nix Self-Signed Codesign";
      description = ''
        Codesigning identity used to re-sign Guillotine.app so that its designated
        requirement is bound to a certificate instead of a cdhash. Set to ""
        to install Guillotine unsigned-and-adhoc, which means macOS drops the
        Accessibility grant on every rebuild and re-prompts. Create the
        identity once with: just neru-selfsign-cert
      '';
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = !cfg.wm.enable || !(config.modules.wm.omniwm.enable or false);
        message = "modules.neru.wm.enable and modules.wm.omniwm.enable cannot both be enabled.";
      }
      {
        assertion = !cfg.wm.enable || !(config.modules.wm.yabai.enable or false);
        message = "modules.neru.wm.enable and modules.wm.yabai.enable cannot both be enabled.";
      }
      {
        assertion = !cfg.wm.enable || !(config.services.skhd.enable or false);
        message = "modules.neru.wm.enable replaces skhd; disable services.skhd.";
      }
      {
        assertion = !cfg.launcher.enable || !(config.modules.switchblade.enable or false);
        message = "modules.neru.launcher.enable replaces Switchblade; disable modules.switchblade.";
      }
    ];

    environment.systemPackages = [ pkg ];

    system.activationScripts.postActivation.text = mkIf (cfg.signingIdentity != "") (mkAfter ''
      echo "re-signing Guillotine.app for a stable Accessibility grant..."
      KC=/Library/Keychains/nix-selfsign.keychain-db
      APP='${signedApp}'
      security list-keychains -d system -s "$KC" /Library/Keychains/System.keychain
      security list-keychains -s "$KC" /Library/Keychains/System.keychain
      if ! security find-identity -v -p codesigning | grep -qF '${cfg.signingIdentity}'; then
        echo "ERROR: codesigning identity '${cfg.signingIdentity}' not found in $KC" >&2
        echo "       run 'just neru-selfsign-cert', or set modules.neru.signingIdentity to \"\"" >&2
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
    '');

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

    home-manager.users.${username} =
      hm@{ ... }:
      {
        xdg.configFile =
          if unified then
            {
              "guillotine/config.toml".text = generatedConfigToml;
            }
            // lib.optionalAttrs cfg.wm.enable {
              "guillotine/skhdrc".text = generatedSkhdrc;
            }
          else
            {
              "neru/config.toml".source =
                hm.config.lib.file.mkOutOfStoreSymlink "${config.my.nixHomeDirectory}/modules/neru/config.toml";
            };
      };
  };
}
