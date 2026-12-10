# modules/wm/omniwm.nix
#
# OmniWM (https://github.com/OmniNull/OmniWM) in place of yabai: it tiles,
# draws its own workspace bar and focused-window border, and takes commands over
# IPC, so skhd calls omniwmctl where modules/wm/skhdrc used to call yabai.
#
# Needs macOS 26+ on Apple Silicon and Mission Control's "Displays have separate
# Spaces" on (the macOS default); OmniWM pauses tiling while it is off. Turning
# this module off and modules.wm.yabai back on reverts the whole stack, since
# sketchybar and jankyborders are configured by modules/wm/yabai.nix.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.modules.wm.omniwm;
  username = config.my.username;
  # Absolute path: the skhd agent runs with launchd's PATH, not the user's.
  omni = args: "${pkgs.omniwm}/bin/omniwmctl command ${args}";
  launcher = import ./skhd-launcher.nix { inherit config; };

  # Focus an app: find its window in the WM and raise it.  Rex's Lua actions
  # call this by name to focus Emacs and Rex; the query-then-focus pair lives
  # in one place instead of being re-derived per caller.
  focusApp = pkgs.writeShellScriptBin "omniwm-focus-app" ''
    set -e
    app="$1"
    if [ -z "$app" ]; then
      echo "usage: omniwm-focus-app <app-name>" >&2
      exit 2
    fi
    id="$(${pkgs.omniwm}/bin/omniwmctl query windows --app "$app" --format json \
      | ${pkgs.jq}/bin/jq -r '.result.payload.windows[0].id // empty')"
    if [ -z "$id" ]; then
      echo "omniwm-focus-app: no window for $app" >&2
      exit 1
    fi
    exec ${pkgs.omniwm}/bin/omniwmctl window focus "$id"
  '';

  # The template doubles as the record of how many workspaces there are, so the
  # skhd chords below cannot drift from it the way a hardcoded count did when a
  # seventh workspace appeared in the GUI.
  wmSettings = builtins.fromTOML (builtins.readFile ./omniwm/settings.toml);

  # The template pins workspaces to displays by displayUUID, which is only
  # valid for the machine whose displays it was generated on. A host that sets
  # workspaceMonitors gets its own per-workspace assignments layered on top of
  # the template's workspaces; unset, the template is used as-is.
  #
  # With syncDisplays enabled (the default), specificDisplay entries can omit
  # `uuid` and name only the monitor: omniwm-sync-displays resolves live
  # (name -> UUID) pairs from betterdisplaycli / omniwmctl on this machine,
  # caches them in ~/.local/state/omniwm/display-uuids.json, and patches both
  # [[workspaces]] and [[routing.arrangements]] in ~/.config/omniwm/settings.toml.
  monitorAssignment =
    a:
    if a.type != "specificDisplay" then
      { type = a.type; }
    else
      {
        type = "specificDisplay";
        output = {
          displayUUID = a.uuid;
          name = a.name;
        };
      };

  bdEnabled = config.modules.betterdisplay.enable or false;
  bdCli = if bdEnabled then "${config.modules.betterdisplay.cliPackage}/bin/betterdisplaycli" else "";
  bdLayout =
    if bdEnabled && config.modules.betterdisplay.layoutScript != null then
      "${config.modules.betterdisplay.layoutScript}/bin/betterdisplay-apply-layout"
    else
      "";

  syncDisplays = pkgs.writeShellApplication {
    name = "omniwm-sync-displays";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.diffutils
      pkgs.jq
      pkgs.yq-go
    ];
    text = ''
      restart=1
      apply_layout=0
      for arg in "$@"; do
        case "$arg" in
          --no-restart) restart=0 ;;
          --apply-layout) apply_layout=1 ;;
          *)
            echo "usage: omniwm-sync-displays [--no-restart] [--apply-layout]" >&2
            exit 2
            ;;
        esac
      done

      SETTINGS="''${OMNIWM_SETTINGS:-${config.my.homeDirectory}/.config/omniwm/settings.toml}"
      CACHE="''${OMNIWM_DISPLAY_CACHE:-${config.my.homeDirectory}/.local/state/omniwm/display-uuids.json}"
      BD="''${BETTERDISPLAYCLI:-${bdCli}}"
      BD_LAYOUT="''${BETTERDISPLAY_APPLY_LAYOUT:-${bdLayout}}"
      OMNIWMCTL="''${OMNIWMCTL:-${pkgs.omniwm}/bin/omniwmctl}"

      state_dir="$(dirname "$CACHE")"
      mkdir -p "$state_dir"
      LOCK_DIR="$state_dir/.sync-displays.lock"
      acquired=0
      for _ in 1 2 3 4 5 6 7 8 9 10; do
        if mkdir "$LOCK_DIR" 2>/dev/null; then
          printf '%s\n' "$$" > "$LOCK_DIR/pid"
          acquired=1
          break
        fi
        if [ -f "$LOCK_DIR/pid" ]; then
          lock_pid="$(cat "$LOCK_DIR/pid" 2>/dev/null || true)"
          if [ -n "$lock_pid" ] && ! kill -0 "$lock_pid" 2>/dev/null; then
            rm -rf "$LOCK_DIR"
            continue
          fi
        fi
        sleep 0.2
      done
      if [ "$acquired" != "1" ]; then
        exit 0
      fi

      MAP_TMP="$(mktemp)"
      OUT_TMP="$(mktemp)"
      CACHE_TMP="$(mktemp)"
      cleanup() {
        rm -f "$MAP_TMP" "$OUT_TMP" "$CACHE_TMP"
        rm -rf "$LOCK_DIR" 2>/dev/null || true
      }
      trap cleanup EXIT

      if [ "$apply_layout" = "1" ] && [ -n "$BD_LAYOUT" ] && [ -x "$BD_LAYOUT" ]; then
        "$BD_LAYOUT" || true
      fi

      cached_map='{}'
      if [ -f "$CACHE" ]; then
        cached_map="$(jq -c 'if type == "object" then . else {} end' "$CACHE" 2>/dev/null || echo '{}')"
      fi

      # Collect live (name -> UUID) pairs from BetterDisplay first, then OmniWM.
      # BetterDisplay outputs comma-separated JSON objects without outer brackets.
      bd_map='{}'
      if [ -n "$BD" ] && [ -x "$BD" ]; then
        raw_bd="$("$BD" get -identifiers 2>/dev/null || true)"
        if [ -n "$raw_bd" ]; then
          bd_map="$(printf '[%s]\n' "$raw_bd" | jq -c '
            [ .[]
              | select((.deviceType == "Display" or .deviceType == "VirtualScreen") and (.UUID // "") != "")
              | .UUID as $u
              | [ .name, .originalName, .productName ]
              | map(select(. != null and . != "") | { (.): $u })
              | add // {}
            ] | add // {}
          ' 2>/dev/null || echo '{}')"
        fi
      fi

      omni_map='{}'
      if [ -n "$OMNIWMCTL" ] && [ -x "$OMNIWMCTL" ]; then
        raw_omni="$("$OMNIWMCTL" query displays --format json 2>/dev/null || true)"
        if [ -n "$raw_omni" ]; then
          omni_map="$(jq -c '
            [ (.result.payload.displays // [])[]
              | select((.name // "") != "" and (.uuid // "") != "")
              | { (.name): .uuid }
            ] | add // {}
          ' <<<"$raw_omni" 2>/dev/null || echo '{}')"
        fi
      fi

      merged_map="$(jq -n -S --argjson c "$cached_map" --argjson b "$bd_map" --argjson o "$omni_map" '$c * $b * $o')"
      printf '%s\n' "$merged_map" > "$CACHE_TMP"
      if [ ! -f "$CACHE" ] || ! cmp -s "$CACHE_TMP" "$CACHE"; then
        mv -f "$CACHE_TMP" "$CACHE"
      fi

      if [ ! -f "$SETTINGS" ] || [ "$merged_map" = "{}" ]; then
        exit 0
      fi

      extract_uuids() {
        yq -p toml -o json '.' "$1" | jq -S -c '
          {
            workspaces: [(.workspaces // [])[] | select(.monitorAssignment.type == "specificDisplay") | {name: .monitorAssignment.output.name, displayUUID: .monitorAssignment.output.displayUUID}],
            routing: [(.routing.arrangements // [])[] | [(.monitors // [])[] | {monitorName, monitorDisplayUUID}]]
          }
        '
      }

      if ! before_uuids="$(extract_uuids "$SETTINGS")"; then
        echo "omniwm-sync-displays: failed to read $SETTINGS, leaving it untouched" >&2
        exit 1
      fi

      printf '%s\n' "$merged_map" > "$MAP_TMP"
      cp "$SETTINGS" "$OUT_TMP"

      # shellcheck disable=SC2016 # $m is a yq variable, not a shell expansion
      if ! MAP_FILE="$MAP_TMP" yq -i -p toml -o toml -P '
        load(strenv(MAP_FILE)) as $m |
        with(.workspaces[] | select(.monitorAssignment.type == "specificDisplay") | .monitorAssignment.output;
          with(select($m[.name] != null); .displayUUID = $m[.name])
        ) |
        with(.routing.arrangements[]?.monitors[]?;
          with(select($m[.monitorName] != null); .monitorDisplayUUID = $m[.monitorName])
        )
      ' "$OUT_TMP"; then
        echo "omniwm-sync-displays: yq patch failed, leaving $SETTINGS untouched" >&2
        exit 1
      fi

      if ! after_uuids="$(extract_uuids "$OUT_TMP")"; then
        echo "omniwm-sync-displays: patched TOML failed validation, leaving $SETTINGS untouched" >&2
        exit 1
      fi

      # Compare resolved UUIDs semantically rather than raw TOML bytes: OmniWM
      # rewrites settings.toml with its own whitespace/table layout on startup,
      # which would otherwise differ from yq's formatting and trigger an
      # endless display-changed -> rewrite -> kickstart loop.
      if [ "$before_uuids" != "$after_uuids" ]; then
        chmod u+rw "$OUT_TMP"
        mv -f "$OUT_TMP" "$SETTINGS"
        if [ "$restart" = "1" ]; then
          /bin/launchctl kickstart -k "gui/$(id -u)/org.nixos.omniwm" || true
        fi
      fi
    '';
  };

  cleanAppRule =
    rule:
    lib.filterAttrs (_: v: v != null) {
      inherit (rule)
        id
        bundleId
        appNameSubstring
        titleSubstring
        titleRegex
        axRole
        axSubrole
        layout
        assignToWorkspace
        initialContainerPrimarySpan
        minWidth
        minHeight
        ;
    };

  extraRuleIds = map (r: r.id) cfg.extraAppRules;
  # Plain bundleId rules (no title/substring/AX matchers) override the template's
  # matching bundleId rule so a host can reassign an app to a different workspace
  # without leaving a conflicting duplicate behind.
  extraPlainBundleIds = map (r: r.bundleId) (
    builtins.filter (
      r:
      (r.bundleId or "") != ""
      && r.appNameSubstring == null
      && r.titleSubstring == null
      && r.titleRegex == null
      && r.axRole == null
      && r.axSubrole == null
    ) cfg.extraAppRules
  );

  mergedAppRules =
    if cfg.extraAppRules == [ ] then
      wmSettings.appRules
    else
      (builtins.filter (
        r:
        !(builtins.elem (r.id or "") extraRuleIds)
        && !(
          (r.bundleId or "") != ""
          && builtins.elem r.bundleId extraPlainBundleIds
          && !(r ? appNameSubstring)
          && !(r ? titleSubstring)
          && !(r ? titleRegex)
          && !(r ? axRole)
          && !(r ? axSubrole)
        )
      ) wmSettings.appRules)
      ++ (map cleanAppRule cfg.extraAppRules);

  finalSettings =
    wmSettings
    //
      lib.optionalAttrs
        (
          cfg.workspaceMonitors != null
          && builtins.length cfg.workspaceMonitors == builtins.length wmSettings.workspaces
        )
        {
          workspaces = map (
            i:
            builtins.elemAt wmSettings.workspaces i
            // {
              monitorAssignment = monitorAssignment (builtins.elemAt cfg.workspaceMonitors i);
            }
          ) (builtins.genList (i: i) (builtins.length wmSettings.workspaces));
        }
    // lib.optionalAttrs (cfg.routingMonitors != null) {
      routing = wmSettings.routing // {
        arrangements = [
          {
            id = (builtins.head wmSettings.routing.arrangements).id;
            monitors = map (m: {
              gridColumn = m.gridColumn;
              gridRow = m.gridRow;
              monitorDisplayUUID = m.uuid;
              monitorName = m.name;
            }) cfg.routingMonitors;
          }
        ];
      };
    }
    // lib.optionalAttrs (cfg.extraAppRules != [ ]) {
      appRules = mergedAppRules;
    };

  # The workspace trio modules/wm/skhdrc had: focus, send, send and follow, for
  # each workspace the settings template declares. omniwmctl takes the 1-based
  # position, not the workspace name, so the count is all this reads from it.
  workspaceKeys = lib.concatStringsSep "\n" (
    builtins.map (n: ''
      cmd - ${n} : ${omni "switch-workspace ${n}"}
      shift + cmd - ${n} : ${omni "move-to-workspace ${n}"}
      ctrl + cmd - ${n} : ${omni "move-to-workspace ${n}"} && ${omni "switch-workspace ${n}"}
    '') (builtins.genList (i: toString (i + 1)) (builtins.length wmSettings.workspaces))
  );

  wmConfig = ''
    # next / previous window in the column or group (was yabai-next-window)
    shift + ctrl + alt - j : ${omni "focus-window down-or-top"}
    shift + ctrl + alt - k : ${omni "focus-window up-or-bottom"}

    # move the whole tile or column (yabai window --swap)
    shift + alt - h : ${omni "move-column left"}
    shift + alt - j : ${omni "move-column down"}
    shift + alt - k : ${omni "move-column up"}
    shift + alt - l : ${omni "move-column right"}

    # move the focused window (yabai window --warp)
    shift + cmd - h : ${omni "move left"}
    shift + cmd - j : ${omni "move down"}
    shift + cmd - k : ${omni "move up"}
    shift + cmd - l : ${omni "move right"}

    # sizing
    shift + alt - 0 : ${omni "balance-sizes"}
    shift + alt - up : ${omni "toggle-fullscreen"}
    shift + alt - left : ${omni "cycle-size backward"}
    shift + alt - right : ${omni "cycle-size forward"}
    # yabai window --resize: grow from the edge the key names
    shift + alt - a : ${omni "resize horizontal grow"}
    shift + alt - d : ${omni "resize horizontal grow"}
    shift + alt - w : ${omni "resize vertical grow"}
    shift + alt - s : ${omni "resize vertical grow"}
    shift + cmd - a : ${omni "resize horizontal shrink"}
    shift + cmd - d : ${omni "resize horizontal shrink"}
    shift + cmd - w : ${omni "resize vertical shrink"}
    shift + cmd - s : ${omni "resize vertical shrink"}
    shift + alt - e : ${omni "toggle-workspace-layout"}

    # workspaces
    cmd + alt - x : ${omni "focus previous"}
    cmd + alt - z : ${omni "switch-workspace prev"}
    cmd + alt - c : ${omni "switch-workspace next"}
    ${workspaceKeys}

    # monitors
    ctrl + alt - x : ${omni "focus-monitor last"}
    ctrl + alt - z : ${omni "focus-monitor prev"}
    ctrl + alt - c : ${omni "focus-monitor next"}
    cmd + alt + shift - h : ${omni "move-to-monitor left"}
    cmd + alt + shift - j : ${omni "move-to-monitor down"}
    cmd + alt + shift - k : ${omni "move-to-monitor up"}
    cmd + alt + shift - l : ${omni "move-to-monitor right"}

    # float / tile the focused window (yabai window --toggle float)
    cmd + alt + shift - t : ${omni "toggle-focused-window-floating"}
    # OmniWM has no space to destroy, so the palette and Overview take the keys
    # that have no native binding worth keeping here
    cmd + alt + shift - p : ${omni "open-command-palette"}
    cmd + alt + shift - o : ${omni "toggle-overview"}

    # reload skhd and restart the WM (the agent is org.nixos.omniwm)
    shift + ctrl + alt - r: ${pkgs.skhd}/bin/skhd -r && \
                            launchctl kickstart -k "gui/$(id -u)/org.nixos.omniwm" && \
                            osascript -e 'display notification "reload skhd and restart OmniWM"'
  '';
in
{
  options.modules.wm.omniwm = {
    enable = lib.mkEnableOption "OmniWM";

    githubInbox = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Refresh the GitHub bar widget's inbox by running gh on a launchd timer.";
    };

    githubInboxInterval = lib.mkOption {
      type = lib.types.port;
      default = 60;
      description = "Seconds between GitHub inbox refreshes.";
    };

    syncDisplays = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Resolve display names to this Mac's live UUIDs via betterdisplaycli /
        omniwmctl, cache them in ~/.local/state/omniwm/display-uuids.json, and
        patch ~/.config/omniwm/settings.toml on switch and on display-changed
        events. Lets `workspaceMonitors` omit per-host UUIDs.
      '';
    };

    workspaceMonitors = lib.mkOption {
      type = lib.types.nullOr (
        lib.types.listOf (
          lib.types.submodule {
            options = {
              type = lib.mkOption {
                type = lib.types.enum [
                  "main"
                  "secondary"
                  "tertiary"
                  "specificDisplay"
                ];
                default = "main";
              };
              name = lib.mkOption {
                type = lib.types.str;
                default = "";
                description = "Display name as reported by BetterDisplay / OmniWM, e.g. \"BenQ RD280U\".";
              };
              uuid = lib.mkOption {
                type = lib.types.str;
                default = "";
                description = "Optional static display UUID fallback. Leave empty when `syncDisplays` is enabled to resolve live UUIDs by name on each host.";
              };
            };
          }
        )
      );
      default = null;
      description = "Per-workspace monitor assignment, in settings.toml template order. Null keeps the template's assignments (whose UUIDs are still rewritten to this host's live UUIDs when `syncDisplays` is enabled).";
    };

    routingMonitors = lib.mkOption {
      type = lib.types.nullOr (
        lib.types.listOf (
          lib.types.submodule {
            options = {
              name = lib.mkOption {
                type = lib.types.str;
                description = "Display name as reported by BetterDisplay / OmniWM, e.g. \"DELL U2723QE\".";
              };
              gridColumn = lib.mkOption {
                type = lib.types.int;
                description = "0-based horizontal position in OmniWM's logical routing grid (left to right).";
              };
              gridRow = lib.mkOption {
                type = lib.types.int;
                default = 0;
                description = "0-based vertical position in OmniWM's logical routing grid (top to bottom).";
              };
              uuid = lib.mkOption {
                type = lib.types.str;
                default = "";
                description = "Optional static display UUID fallback; left empty when `syncDisplays` resolves it by name.";
              };
            };
          }
        )
      );
      default = null;
      description = ''
        Per-host override for `routing.arrangements` (used by focus-monitor /
        move-to-monitor when macOS displays are arranged in a corner-only
        staircase). Null keeps the template's monitors.
      '';
    };

    extraAppRules = lib.mkOption {
      type = lib.types.listOf (
        lib.types.submodule {
          options = {
            id = lib.mkOption {
              type = lib.types.str;
              description = "Stable UUID for the rule (`uuidgen`).";
            };
            bundleId = lib.mkOption {
              type = lib.types.str;
              default = "";
              description = "macOS bundle identifier (e.g. \"com.tinyspeck.slackmacgap\").";
            };
            appNameSubstring = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
            };
            titleSubstring = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
            };
            titleRegex = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
            };
            axRole = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
            };
            axSubrole = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
            };
            layout = lib.mkOption {
              type = lib.types.nullOr (
                lib.types.enum [
                  "auto"
                  "tile"
                  "float"
                ]
              );
              default = null;
            };
            assignToWorkspace = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = null;
              description = "Workspace name (\"1\"..\"9\") to route matching windows onto.";
            };
            initialContainerPrimarySpan = lib.mkOption {
              type = lib.types.nullOr lib.types.float;
              default = null;
            };
            minWidth = lib.mkOption {
              type = lib.types.nullOr lib.types.float;
              default = null;
            };
            minHeight = lib.mkOption {
              type = lib.types.nullOr lib.types.float;
              default = null;
            };
          };
        }
      );
      default = [ ];
      description = ''
        Host-specific OmniWM app rules layered onto `settings.toml`'s `appRules`.
        A rule with the same `id` (or plain `bundleId` without title/AX filters)
        replaces the template's entry; other entries are appended.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !config.modules.wm.yabai.enable;
        message = "modules.wm.omniwm and modules.wm.yabai cannot both be enabled: two window managers cannot tile the same windows.";
      }
      {
        assertion =
          cfg.workspaceMonitors == null
          || builtins.length cfg.workspaceMonitors == builtins.length wmSettings.workspaces;
        message = "modules.wm.omniwm.workspaceMonitors must list one entry per workspace in modules/wm/omniwm/settings.toml (${toString (builtins.length wmSettings.workspaces)}).";
      }
      {
        assertion =
          cfg.workspaceMonitors == null
          || lib.all (
            a: a.type != "specificDisplay" || (a.name != "" && (cfg.syncDisplays || a.uuid != ""))
          ) cfg.workspaceMonitors;
        message = "modules.wm.omniwm.workspaceMonitors entries with type \"specificDisplay\" need `name` (and `uuid` when `syncDisplays` is disabled).";
      }
      {
        assertion =
          cfg.routingMonitors == null
          || lib.all (m: m.name != "" && (cfg.syncDisplays || m.uuid != "")) cfg.routingMonitors;
        message = "modules.wm.omniwm.routingMonitors entries need `name` (and `uuid` when `syncDisplays` is disabled).";
      }
    ];

    home-manager.users.${username} =
      hm@{ ... }:
      {
        home.packages = [
          pkgs.omniwm
          focusApp
        ]
        ++ lib.optional cfg.syncDisplays syncDisplays;

        # OmniWM reloads settings.toml while it is running. mergetools first
        # writes workspace/routing UUIDs as "" (hosts omit them; syncDisplays
        # fills them next). That empty-UUID document is rejected as a unit, and
        # OmniWM replaces the live file with defaults -- ipcEnabled off among
        # them -- which is the recurring "shell/IPC dead after switch" failure.
        # Park the agent (and the display-sync watcher) so nothing reloads the
        # mid-switch file; postActivation kickstarts both again after sync.
        home.activation.omniwm-pause =
          hm.config.lib.dag.entryBefore
            [
              "omniwm-settings"
              "omniwm-shell"
            ]
            ''
              if [ -z "''${DRY_RUN:-}" ]; then
                /bin/launchctl bootout "gui/$(id -u)/org.nixos.omniwm" 2>/dev/null || true
                /bin/launchctl bootout "gui/$(id -u)/org.nixos.omniwm-display-sync" 2>/dev/null || true
              fi
            '';

        # Runs immediately after mergetools writes settings.toml so this host's
        # live/cached display UUIDs land in settings.toml before postActivation
        # kickstarts OmniWM.
        home.activation.omniwm-sync-displays = lib.mkIf cfg.syncDisplays (
          hm.config.lib.dag.entryAfter [ "omniwm-settings" ] ''
            if [ -z "''${DRY_RUN:-}" ]; then
              "${syncDisplays}/bin/omniwm-sync-displays" --no-restart || true
            fi
          ''
        );

        # The GitHub inbox button, ported from modules/wm/sketchybar/plugins/github.sh
        # (see modules/wm/omniwm/widgets/github). It reads what the
        # omniwm-github-inbox agent publishes, so there is no token to give OmniWM
        # and no host to allow -- gh still does the auth, as it did for sketchybar.
        # The top-level shell/widgets folder serves every profile; add it to a lane
        # in Settings > Styles & Widgets > Bar.
        xdg.configFile."omniwm/shell/widgets/github".source = ./omniwm/widgets/github;

        # OmniWM owns this file: its Settings window rewrites settings.toml, so the
        # path has to be a regular file OmniWM can write, not a symlink back to the
        # store that the next switch clobbers (force re-linked the template and the
        # GUI edits made since were simply gone). mergetools merges the document
        # below into whatever is there instead: the keys we declare win, keys only
        # OmniWM writes (new schema keys after an upgrade, state it adds) survive,
        # and a symlinked or read-only target is materialised to a writable file.
        # Backups land next to the target as settings.toml.backup.<ts> and
        # ~/.config/omniwm/.settings.toml.nix-managed shows what Nix forces.
        #
        # The template stays the whole document -- see the comment at its top.
        mergetools.omniwm-settings = {
          target = "${config.my.homeDirectory}/.config/omniwm/settings.toml";
          format = "toml";
          force = true;
          settings = finalSettings;
        };

        # Same approach for the shell profile lanes (the bar): OmniWM rewrites
        # this file too, so merge in place instead of symlinking.
        mergetools.omniwm-shell = {
          target = "${config.my.homeDirectory}/.config/omniwm/shell/shell.toml";
          format = "toml";
          force = true;
          settings = builtins.fromTOML (builtins.readFile ./omniwm/shell.toml);
        };
      };

    services.skhd = {
      enable = true;
      skhdConfig = ''
        # launcher chords shared with modules/wm/yabai.nix
        ${launcher.config}

        # layout chords
        ${wmConfig}
      '';
    };

    launchd.user.agents.skhd.serviceConfig = {
      StandardOutPath = "/tmp/skhd.log";
      StandardErrorPath = "/tmp/skhd.log";
    };

    # skhd never re-creates its CGEventTap after sleep/wake and never checks the
    # result of CGEventTapCreate, so a tap lost across sleep leaves it up,
    # silent and deaf. Same reason as the copy in modules/wm/yabai.nix.
    launchd.user.agents.skhd-watchdog = {
      serviceConfig = {
        ProgramArguments = [
          "/bin/sh"
          "-c"
          "/bin/launchctl kickstart -k gui/$(id -u '${username}')/org.nixos.skhd"
        ];
        RunAtLoad = true;
        # in secs
        StartInterval = 900;
      };
    };

    # The GitHub widget renders what this agent publishes; a Luau widget cannot
    # start a program, so gh runs here instead -- the same pair of programs the
    # sketchybar plugin drove, github-notifications-filter.py shared with it, so
    # the dismissed-thread log comes along too. launchd gives no PATH, and the
    # skhd lesson above applies: name the programs it needs.
    launchd.user.agents.omniwm-github-inbox = lib.mkIf cfg.githubInbox {
      serviceConfig = {
        ProgramArguments = [
          "/bin/sh"
          "${./omniwm/github-inbox.sh}"
        ];
        EnvironmentVariables = {
          PATH = lib.makeBinPath [
            pkgs.gh
            pkgs.coreutils
            pkgs.git
            pkgs.jq
            pkgs.python3
            pkgs.omniwm
          ];
          FILTER = "${./sketchybar/plugins/github-notifications-filter.py}";
          GITHUB_NOTIFICATIONS_LOG_DIR = "${config.my.homeDirectory}/.local/state/omniwm";
        };
        RunAtLoad = true;
        StartInterval = cfg.githubInboxInterval;
        StandardOutPath = "/tmp/omniwm-github-inbox.log";
        StandardErrorPath = "/tmp/omniwm-github-inbox.log";
      };
    };

    launchd.user.agents.omniwm = {
      serviceConfig = {
        Program = "${pkgs.omniwm}/Applications/OmniWM.app/Contents/MacOS/OmniWM";
        RunAtLoad = true;
        KeepAlive = true;
        StandardOutPath = "/tmp/omniwm.log";
        StandardErrorPath = "/tmp/omniwm.err.log";
      };
    };

    # Watch OmniWM's display-changed events so plugging in a monitor enforces
    # any declared BetterDisplay layout and learns/syncs that display's UUID
    # into settings.toml automatically (restarting OmniWM only if a UUID changed).
    launchd.user.agents.omniwm-display-sync = lib.mkIf cfg.syncDisplays {
      serviceConfig = {
        ProgramArguments = [
          "${pkgs.omniwm}/bin/omniwmctl"
          "watch"
          "display-changed"
          "--no-send-initial"
          "--reconnect"
          "--exec"
          "${syncDisplays}/bin/omniwm-sync-displays"
          "--apply-layout"
        ];
        RunAtLoad = true;
        KeepAlive = true;
        StandardOutPath = "/tmp/omniwm-display-sync.log";
        StandardErrorPath = "/tmp/omniwm-display-sync.log";
      };
    };

    system.activationScripts.postActivation.text = lib.mkAfter ''
      # OmniWM needs Accessibility and Input Monitoring before it will manage
      # windows; without them it stays up and quietly manages nothing. Grant
      # them by bundle id, the same way modules/wm/yabai.nix does for yabai,
      # then restart the agent so it re-reads its permissions. First launch
      # still prompts (and Screen Recording for Overview thumbnails stays a
      # manual grant): a TCC row for a notarized app without its code
      # requirement is not always honoured.
      TCCUTIL="${pkgs.tccutil-manage}/bin/tccutil-manage"
      echo "Granting Accessibility and Input Monitoring to OmniWM..."
      "$TCCUTIL" --insert com.barut.OmniWM || true
      "$TCCUTIL" --service kTCCServiceListenEvent --insert com.barut.OmniWM || true
      # bootout during HM activation (omniwm-pause) unloads the jobs from the
      # gui/<uid> domain; bootstrap loads them back (and starts them via
      # RunAtLoad) once settings.toml has real UUIDs, while kickstart restarts
      # them if they were already loaded.
      uid="$(id -u '${username}')"
      for agent in org.nixos.omniwm${lib.optionalString cfg.syncDisplays " org.nixos.omniwm-display-sync"}; do
        plist="${config.my.homeDirectory}/Library/LaunchAgents/$agent.plist"
        if [ -f "$plist" ]; then
          launchctl enable "gui/$uid/$agent" 2>/dev/null || true
          if launchctl print "gui/$uid/$agent" >/dev/null 2>&1; then
            launchctl kickstart -k "gui/$uid/$agent" || true
          else
            launchctl bootstrap "gui/$uid" "$plist" || true
          fi
        fi
      done
    '';
  };
}
