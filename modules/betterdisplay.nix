# macOS: BetterDisplay from nixpkgs (pkgs.betterdisplay).
# Replaces the nix-casks bundle so updates track nixpkgs directly; Home Manager
# copies BetterDisplay.app into ~/Applications/Home Manager Apps and this module
# registers that path as a login item when enabled.
#
# Also exposes `betterdisplaycli` (wrapping the CLI built into BetterDisplay.app)
# and optional declarative display layout enforcement (`betterdisplay-apply-layout`).
{
  config,
  lib,
  options,
  pkgs,
  ...
}:
let
  cfg = config.modules.betterdisplay;
  appPath = "${config.my.homeDirectory}/Applications/Home Manager Apps/BetterDisplay.app";

  # BetterDisplay ships its CLI directly inside the .app bundle (the same binary
  # accepts CLI operations and talks to the running app over IPC). Wrapping it
  # as a package puts `betterdisplaycli` on PATH and lets other modules (like
  # OmniWM) reference it cleanly from the store.
  cliPackage = pkgs.writeShellApplication {
    name = "betterdisplaycli";
    text = ''
      exec "${appPath}/Contents/MacOS/BetterDisplay" "$@"
    '';
  };

  displaySubmodule = lib.types.submodule (
    { name, ... }:
    {
      options = {
        name = lib.mkOption {
          type = lib.types.str;
          default = name;
          description = "Display name as reported by BetterDisplay (e.g. \"BenQ RD280U\").";
        };

        alphanumericSerial = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = "Optional hardware serial (`-alphanumericSerial`) to disambiguate identical monitors.";
        };

        main = lib.mkOption {
          type = lib.types.nullOr lib.types.bool;
          default = null;
          description = "Set this display as the macOS main display when connected.";
        };

        resolution = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "1920x1280";
          description = "Logical resolution in WIDTHxHEIGHT format.";
        };

        hiDPI = lib.mkOption {
          type = lib.types.nullOr lib.types.bool;
          default = null;
          description = "Enable or disable HiDPI rendering for this display.";
        };

        rotation = lib.mkOption {
          type = lib.types.nullOr (
            lib.types.enum [
              0
              90
              180
              270
            ]
          );
          default = null;
          description = "Display rotation in degrees (requires BetterDisplay Pro).";
        };

        placement = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "-1080x0";
          description = "Logical coordinate placement in XxY format (relative to the main display's 0x0 top-left).";
        };

        refreshRate = lib.mkOption {
          type = lib.types.nullOr (
            lib.types.oneOf [
              lib.types.int
              lib.types.float
              lib.types.str
            ]
          );
          default = null;
          example = 60;
          description = "Refresh rate in Hz.";
        };

        protectResolution = lib.mkOption {
          type = lib.types.nullOr lib.types.bool;
          default = null;
          description = "Protect the display's resolution (requires BetterDisplay Pro).";
        };

        protectRotation = lib.mkOption {
          type = lib.types.nullOr lib.types.bool;
          default = null;
          description = "Protect the display's rotation (requires BetterDisplay Pro).";
        };

        protectAsMain = lib.mkOption {
          type = lib.types.nullOr lib.types.bool;
          default = null;
          description = "Protect the display's main-display status (requires BetterDisplay Pro).";
        };
      };
    }
  );

  displaysSpec = pkgs.writeText "betterdisplay-displays.json" (
    builtins.toJSON (lib.attrValues cfg.displays)
  );

  # Idempotently applies declared display properties to currently connected
  # displays. Checks current values before calling `set` so an already-matching
  # desk layout causes zero modesets or display-changed event loops.
  layoutScript = pkgs.writeShellApplication {
    name = "betterdisplay-apply-layout";
    runtimeInputs = [
      pkgs.jq
    ];
    text = ''
      BD="''${BETTERDISPLAYCLI:-${cliPackage}/bin/betterdisplaycli}"
      SPEC="''${BETTERDISPLAY_SPEC:-${displaysSpec}}"

      if [ ! -x "$BD" ]; then
        exit 0
      fi

      # BetterDisplay outputs comma-separated JSON objects without outer brackets.
      raw="$("$BD" get -identifiers 2>/dev/null || true)"
      if [ -z "$raw" ]; then
        exit 0
      fi

      connected="$(printf '[%s]\n' "$raw" | jq -c '[.[] | select(.deviceType == "Display" or .deviceType == "VirtualScreen")]' 2>/dev/null || echo '[]')"
      if [ "$connected" = "[]" ]; then
        exit 0
      fi

      is_connected() {
        local serial="$1"
        local name="$2"
        if [ -n "$serial" ]; then
          jq -e --arg s "$serial" 'any(.[]; .alphanumericSerial == $s)' <<<"$connected" >/dev/null
        else
          jq -e --arg n "$name" 'any(.[]; .name == $n or .originalName == $n or .productName == $n)' <<<"$connected" >/dev/null
        fi
      }

      selector_arg() {
        local serial="$1"
        local name="$2"
        if [ -n "$serial" ]; then
          printf -- '-alphanumericSerial=%s' "$serial"
        else
          printf -- '-name=%s' "$name"
        fi
      }

      bool_onoff() {
        if [ "$1" = "true" ]; then
          printf 'on'
        else
          printf 'off'
        fi
      }

      # Pass 1: main display first, since placement coordinates are relative to main (0x0).
      while IFS= read -r entry; do
        [ -z "$entry" ] && continue
        main="$(jq -r '.main // empty' <<<"$entry")"
        [ "$main" = "true" ] || continue
        name="$(jq -r '.name' <<<"$entry")"
        serial="$(jq -r '.alphanumericSerial // empty' <<<"$entry")"
        is_connected "$serial" "$name" || continue
        sel="$(selector_arg "$serial" "$name")"
        cur_main="$("$BD" get "$sel" -main 2>/dev/null || true)"
        if [ "$cur_main" != "true" ]; then
          "$BD" set "$sel" -main=on || true
        fi
      done < <(jq -c '.[]' "$SPEC")

      # Pass 2: rotation, mode (resolution/hiDPI/refreshRate), placement, protection.
      while IFS= read -r entry; do
        [ -z "$entry" ] && continue
        name="$(jq -r '.name' <<<"$entry")"
        serial="$(jq -r '.alphanumericSerial // empty' <<<"$entry")"
        is_connected "$serial" "$name" || continue
        sel="$(selector_arg "$serial" "$name")"

        rotation="$(jq -r 'if .rotation == null then "" else (.rotation | tostring) end' <<<"$entry")"
        if [ -n "$rotation" ]; then
          cur_rot="$("$BD" get "$sel" -rotation 2>/dev/null || true)"
          if [ "$cur_rot" != "$rotation" ]; then
            "$BD" set "$sel" "-rotation=$rotation" || true
          fi
        fi

        resolution="$(jq -r '.resolution // empty' <<<"$entry")"
        hidpi="$(jq -r 'if .hiDPI == null then "" else (.hiDPI | tostring) end' <<<"$entry")"
        refresh="$(jq -r 'if .refreshRate == null then "" else (.refreshRate | tostring) end' <<<"$entry")"
        mode_args=()
        mode_dirty=0

        if [ -n "$resolution" ]; then
          mode_args+=("-resolution=$resolution")
          cur_res="$("$BD" get "$sel" -resolution 2>/dev/null || true)"
          if [ "$cur_res" != "$resolution" ]; then
            mode_dirty=1
          fi
        fi

        if [ -n "$hidpi" ]; then
          want_hidpi="$(bool_onoff "$hidpi")"
          mode_args+=("-hiDPI=$want_hidpi")
          cur_hidpi="$("$BD" get "$sel" -hiDPI 2>/dev/null || true)"
          if [ "$cur_hidpi" != "$want_hidpi" ]; then
            mode_dirty=1
          fi
        fi

        if [ -n "$refresh" ]; then
          want_hz="''${refresh%Hz}"
          mode_args+=("-refreshRate=$want_hz")
          cur_hz="$("$BD" get "$sel" -refreshRate 2>/dev/null || true)"
          cur_hz="''${cur_hz%Hz}"
          if [ "$cur_hz" != "$want_hz" ]; then
            mode_dirty=1
          fi
        fi

        if [ "$mode_dirty" = "1" ] && [ "''${#mode_args[@]}" -gt 0 ]; then
          "$BD" set "$sel" "''${mode_args[@]}" || true
        fi

        placement="$(jq -r '.placement // empty' <<<"$entry")"
        if [ -n "$placement" ]; then
          cur_place="$("$BD" get "$sel" -placement 2>/dev/null || true)"
          if [ "$cur_place" != "$placement" ]; then
            "$BD" set "$sel" "-placement=$placement" || true
          fi
        fi

        for flag in protectResolution protectRotation protectAsMain; do
          val="$(jq -r --arg k "$flag" 'if .[$k] == null then "" else (.[$k] | tostring) end' <<<"$entry")"
          if [ -n "$val" ]; then
            "$BD" set "$sel" "-$flag=$(bool_onoff "$val")" || true
          fi
        done
      done < <(jq -c '.[]' "$SPEC")
    '';
  };
in
{
  options.modules.betterdisplay = {
    enable = lib.mkEnableOption "BetterDisplay";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.betterdisplay;
      defaultText = lib.literalExpression "pkgs.betterdisplay";
      description = ''
        BetterDisplay package. Home Manager copies BetterDisplay.app into
        ~/Applications/Home Manager Apps.
      '';
    };

    cliPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      default = cliPackage;
      description = ''
        Wrapper script (`betterdisplaycli`) invoking BetterDisplay's bundled CLI.
        Exposed read-only so other modules can reference it directly.
      '';
    };

    layoutScript = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      readOnly = true;
      default = if cfg.displays != { } then layoutScript else null;
      description = ''
        Script (`betterdisplay-apply-layout`) that enforces `modules.betterdisplay.displays`
        for currently connected monitors, or null when no displays are declared.
      '';
    };

    startAtLogin = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Register BetterDisplay.app as a macOS login item.";
    };

    applyOnActivation = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Run `betterdisplay-apply-layout` during Home Manager activation when `displays` is non-empty.";
    };

    displays = lib.mkOption {
      type = lib.types.attrsOf displaySubmodule;
      default = { };
      description = ''
        Declarative display properties applied by `betterdisplay-apply-layout`
        whenever matching monitors are connected.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username} =
      hm@{ ... }:
      {
        home.packages = [
          cfg.package
          cliPackage
        ]
        ++ lib.optional (cfg.displays != { }) layoutScript;

        home.activation.betterdisplay-apply-layout =
          lib.mkIf (cfg.displays != { } && cfg.applyOnActivation)
            (
              hm.config.lib.dag.entryAfter [ "copyApps" ] ''
                if [ -z "''${DRY_RUN:-}" ]; then
                  "${layoutScript}/bin/betterdisplay-apply-layout" || true
                fi
              ''
            );
      };

    environment.loginItems.items = lib.mkIf (
      cfg.startAtLogin && options ? environment.loginItems.items
    ) (lib.mkAfter [ appPath ]);
  };
}
