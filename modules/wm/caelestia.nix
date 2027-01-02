{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.wm.caelestia;
  lua = lib.generators.mkLuaInline;
  str = lib.generators.toLua { };
  esc = builtins.fromJSON ''"\u001b"'';
  # packages/default.nix overlays pkgs.dart with a macOS-arm64-only binary,
  # which breaks pkgs.adw-gtk3 -> dart-sass on Linux. Pull the unoverlaid
  # nixpkgs derivation so Linux builds fetch cleanly from cache.nixos.org.
  adwGtk3 = inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system}.adw-gtk3;

  bind = keys: expr: {
    _args = [
      keys
      (lua expr)
    ];
  };

  bindOpts = keys: expr: opts: {
    _args = [
      keys
      (lua expr)
      opts
    ];
  };

  workspaceBinds = lib.concatMap (
    i:
    let
      key = toString (lib.mod i 10);
      n = toString i;
    in
    [
      (bind "SUPER + ${key}" "hl.dsp.focus({ workspace = ${n} })")
      (bind "SUPER + SHIFT + ${key}" "hl.dsp.window.move({ workspace = ${n} })")
    ]
  ) (lib.range 1 10);
in
{
  options.modules.wm.caelestia = {
    enable = lib.mkEnableOption "Caelestia desktop shell with Hyprland";

    monitors = lib.mkOption {
      type = lib.types.listOf (lib.types.attrsOf lib.types.anything);
      default = [ ];
      description = "Hyprland monitor rules passed to hl.monitor; a catch-all preferred/auto fallback rule is always appended.";
    };

    terminal = lib.mkOption {
      type = lib.types.str;
      default = "alacritty";
      description = "Default terminal command.";
    };

    editor = lib.mkOption {
      type = lib.types.str;
      default = "emacs";
      description = "Default editor command.";
    };

    browser = lib.mkOption {
      type = lib.types.str;
      default = "librewolf";
      description = "Default browser command.";
    };

    shellSettings = lib.mkOption {
      type = lib.types.attrsOf lib.types.anything;
      default = { };
      description = "Extra settings merged into programs.caelestia.settings (shell.json).";
    };

    cliSettings = lib.mkOption {
      type = lib.types.attrsOf lib.types.anything;
      default = { };
      description = "Settings passed to programs.caelestia.cli.settings (cli.json).";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !config.modules.wm.xmonad.enable;
        message = "modules.wm.caelestia and modules.wm.xmonad cannot both be enabled.";
      }
    ];

    programs.hyprland.enable = true;

    services.displayManager = {
      sddm = {
        enable = true;
        wayland.enable = true;
      };
      defaultSession = "hyprland";
    };

    security.pam.services.sddm.enableGnomeKeyring = true;

    services.dbus = {
      enable = true;
      packages = [ pkgs.dconf ];
    };

    networking.networkmanager.enable = true;
    hardware.bluetooth.enable = true;
    services.upower.enable = true;
    services.udisks2.enable = true;
    services.power-profiles-daemon.enable = true;
    # nixos-hardware laptop profiles (e.g. dell-xps-13-9300) enable tlp, which
    # conflicts with power-profiles-daemon required by Caelestia's power widget.
    services.tlp.enable = lib.mkForce false;
    services.gnome.gnome-keyring.enable = true;

    hardware.i2c.enable = true;
    users.users.${config.my.username}.extraGroups = [ "i2c" ];

    home-manager.users.${config.my.username} = {
      imports = [ inputs.caelestia-shell.homeManagerModules.default ];

      systemd.user.services.caelestia.Service.KillMode = "process";

      programs.caelestia = {
        enable = true;
        systemd.enable = true;
        settings = lib.recursiveUpdate {
          background = {
            visualiser = {
              enabled = true;
              autoHide = true;
              rounding = 1;
              spacing = 1;
            };
            desktopClock = {
              enabled = true;
              position = "bottom-right";
            };
          };
          bar.workspaces = {
            showWindows = true;
            activeTrail = true;
          };
          general.apps = {
            terminal = [ cfg.terminal ];
            audio = [ "pwvucontrol" ];
            playback = [ "mpv" ];
          };
          launcher = {
            vimKeybinds = true;
            useFuzzy = {
              apps = true;
              actions = true;
              schemes = true;
              wallpapers = true;
            };
          };
        } cfg.shellSettings;
        cli = {
          enable = true;
          settings = cfg.cliSettings;
        };
      };

      programs.btop = {
        enable = true;
        settings = {
          color_theme = "caelestia";
          theme_background = false;
        };
      };

      programs.fastfetch.settings = {
        "$schema" = "https://github.com/fastfetch-cli/fastfetch/raw/dev/doc/json_schema.json";
        logo = null;
        display = {
          separator = "  ";
          color = "white";
          constants = [
            "${esc}[37m"
            "${esc}[38;5;16m"
            "${esc}[38;5;17m"
            "${esc}[38;5;18m"
          ];
        };
        modules = [
          "break"
          {
            type = "custom";
            key = "╭───────────────────────────────────╮";
          }
          {
            type = "kernel";
            key = "│ {$2}{$1}  kernel";
            format = "{$2}{release>22}{$1} │";
          }
          {
            type = "uptime";
            key = "│   uptime";
            format = "{formatted>22} │";
          }
          {
            type = "shell";
            key = "│ {$2}{$1}  shell ";
            format = "{$2}{pretty-name>22}{$1} │";
          }
          {
            type = "command";
            key = "│ {$3}{$1}  mem   ";
            text = "free -m | awk 'NR==2{printf \"%.2f GiB / %.2f GiB\",$3/1024,$2/1024}'";
            format = "{$3}{>22}{$1} │";
          }
          {
            type = "packages";
            key = "│   pkgs  ";
            format = "{all>22} │";
          }
          {
            type = "command";
            key = "│ {$2}{$1}  user  ";
            text = "echo $USER";
            format = "{$2}{>22}{$1} │";
          }
          {
            type = "command";
            key = "│   hname ";
            text = "hostnamectl hostname";
            format = "{>22} │";
          }
          {
            type = "os";
            key = "│ {$4}󰻀{$1}  distro";
            format = "{$4}{pretty-name>22}{$1} │";
          }
          {
            type = "custom";
            key = "╰───────────────────────────────────╯";
          }
          "break"
        ];
      };

      programs.zsh.initContent = lib.mkAfter ''
        if [[ -n "$WAYLAND_DISPLAY" && -r "$HOME/.local/state/caelestia/sequences.txt" ]]; then
          command cat "$HOME/.local/state/caelestia/sequences.txt"
        fi
      '';

      home.file = {
        ".face".source = ../../pictures/meditate.png;
        "Pictures/Wallpapers/haskell-red-noise.png".source = ../../pictures/haskell-red-noise.png;
        "Pictures/Wallpapers/nix-wallpaper-dracula.png".source = ../../pictures/nix-wallpaper-dracula.png;
        "Pictures/Wallpapers/mountains-clouds-landscape-4k-d6-3840x2400.jpg".source =
          ../../pictures/mountains-clouds-landscape-4k-d6-3840x2400.jpg;
      };

      home.packages = with pkgs; [
        cava
        cliphist
        wl-clipboard
        fuzzel
        grim
        slurp
        swappy
        hyprpicker
        libnotify
        pwvucontrol
        xdg-utils
      ];

      services.hyprpolkitagent.enable = true;
      services.cliphist.enable = true;
      services.udiskie = {
        enable = true;
        tray = "auto";
      };
      services.gnome-keyring.enable = true;

      home.pointerCursor = {
        enable = true;
        name = "Vanilla-DMZ-AA";
        package = pkgs.vanilla-dmz;
        size = 24;
        gtk.enable = true;
        hyprcursor.enable = true;
      };

      gtk = {
        enable = true;
        theme = {
          name = "adw-gtk3-dark";
          package = adwGtk3;
        };
      };

      wayland.windowManager.hyprland = {
        enable = true;
        package = config.programs.hyprland.package;
        portalPackage = config.programs.hyprland.portalPackage;
        configType = "lua";
        systemd.enable = true;

        settings = {
          env = [
            {
              _args = [
                "GDK_BACKEND"
                "wayland,x11,*"
              ];
            }
            {
              _args = [
                "QT_QPA_PLATFORM"
                "wayland;xcb"
              ];
            }
            {
              _args = [
                "QT_WAYLAND_DISABLE_WINDOWDECORATION"
                "1"
              ];
            }
            {
              _args = [
                "QT_AUTO_SCREEN_SCALE_FACTOR"
                "1"
              ];
            }
            {
              _args = [
                "SDL_VIDEODRIVER"
                "wayland,x11"
              ];
            }
            {
              _args = [
                "CLUTTER_BACKEND"
                "wayland"
              ];
            }
            {
              _args = [
                "ELECTRON_OZONE_PLATFORM_HINT"
                "auto"
              ];
            }
            {
              _args = [
                "NIXOS_OZONE_WL"
                "1"
              ];
            }
            {
              _args = [
                "_JAVA_AWT_WM_NONREPARENTING"
                "1"
              ];
            }
            {
              _args = [
                "LIBVA_DRIVER_NAME"
                "iHD"
              ];
            }
          ];

          monitor = cfg.monitors ++ [
            {
              output = "";
              mode = "preferred";
              position = "auto";
              scale = "auto";
            }
          ];

          config = {
            general = {
              border_size = 1;
              gaps_in = 5;
              gaps_out = 10;
              gaps_workspaces = 20;
              resize_on_border = true;
              allow_tearing = false;
              layout = "dwindle";
            };

            decoration = {
              rounding = 15;
              rounding_power = 2;
              blur = {
                enabled = true;
                size = 6;
                passes = 2;
                popups = true;
                ignore_opacity = true;
                new_optimizations = true;
                vibrancy = 0.1696;
              };
              shadow = {
                enabled = true;
                range = 15;
                render_power = 4;
              };
            };

            animations = {
              enabled = true;
            };

            gestures = {
              workspace_swipe_distance = 700;
              workspace_swipe_cancel_ratio = 0.15;
              workspace_swipe_min_speed_to_force = 5;
              workspace_swipe_direction_lock = true;
              workspace_swipe_direction_lock_threshold = 10;
              workspace_swipe_create_new = true;
            };

            input = {
              kb_layout = "us";
              repeat_delay = 200;
              repeat_rate = 40;
              follow_mouse = 1;
              touchpad = {
                disable_while_typing = true;
                natural_scroll = true;
              };
            };

            misc = {
              disable_hyprland_logo = true;
              force_default_wallpaper = 0;
              allow_session_lock_restore = true;
              session_lock_xray = true;
              mouse_move_enables_dpms = true;
              key_press_enables_dpms = true;
            };

            xwayland = {
              force_zero_scaling = true;
            };
          };

          bind = [
            # Caelestia shell global shortcuts
            (bind "SUPER + Space" ''hl.dsp.global("caelestia:launcher")'')
            (bind "SUPER + D" ''hl.dsp.global("caelestia:dashboard")'')
            (bind "SUPER + N" ''hl.dsp.global("caelestia:sidebar")'')
            (bind "SUPER + U" ''hl.dsp.global("caelestia:utilities")'')
            (bind "SUPER + Escape" ''hl.dsp.global("caelestia:session")'')
            (bindOpts "SUPER + SHIFT + N" ''hl.dsp.global("caelestia:clearNotifs")'' { locked = true; })
            (bind "SUPER + SHIFT + Space" ''hl.dsp.global("caelestia:showall")'')
            (bind "CTRL + SHIFT + ALT + L" ''hl.dsp.global("caelestia:lock")'')
            (bind "CTRL + SUPER + ALT + R" ''hl.dsp.exec_cmd("systemctl --user restart caelestia.service")'')

            # Applications
            (bind "SUPER + Return" "hl.dsp.exec_cmd(${str cfg.terminal})")
            (bind "SUPER + E" "hl.dsp.exec_cmd(${str cfg.editor})")
            (bind "SUPER + B" "hl.dsp.exec_cmd(${str cfg.browser})")

            # Window management
            (bind "SUPER + Q" "hl.dsp.window.close()")
            (bind "SUPER + T" ''hl.dsp.window.float({ action = "toggle" })'')
            (bind "SUPER + F" ''hl.dsp.window.fullscreen({ mode = "fullscreen", action = "toggle" })'')

            # Focus direction (vim + arrows)
            (bind "SUPER + H" ''hl.dsp.focus({ direction = "left" })'')
            (bind "SUPER + J" ''hl.dsp.focus({ direction = "down" })'')
            (bind "SUPER + K" ''hl.dsp.focus({ direction = "up" })'')
            (bind "SUPER + L" ''hl.dsp.focus({ direction = "right" })'')
            (bind "SUPER + left" ''hl.dsp.focus({ direction = "left" })'')
            (bind "SUPER + down" ''hl.dsp.focus({ direction = "down" })'')
            (bind "SUPER + up" ''hl.dsp.focus({ direction = "up" })'')
            (bind "SUPER + right" ''hl.dsp.focus({ direction = "right" })'')

            # Move window direction (vim + arrows)
            (bind "SUPER + SHIFT + H" ''hl.dsp.window.move({ direction = "left" })'')
            (bind "SUPER + SHIFT + J" ''hl.dsp.window.move({ direction = "down" })'')
            (bind "SUPER + SHIFT + K" ''hl.dsp.window.move({ direction = "up" })'')
            (bind "SUPER + SHIFT + L" ''hl.dsp.window.move({ direction = "right" })'')
            (bind "SUPER + SHIFT + left" ''hl.dsp.window.move({ direction = "left" })'')
            (bind "SUPER + SHIFT + down" ''hl.dsp.window.move({ direction = "down" })'')
            (bind "SUPER + SHIFT + up" ''hl.dsp.window.move({ direction = "up" })'')
            (bind "SUPER + SHIFT + right" ''hl.dsp.window.move({ direction = "right" })'')

            # Mouse drag / resize
            (bindOpts "SUPER + mouse:272" "hl.dsp.window.drag()" { mouse = true; })
            (bindOpts "SUPER + mouse:273" "hl.dsp.window.resize()" { mouse = true; })

            # Brightness
            (bindOpts "XF86MonBrightnessUp" ''hl.dsp.global("caelestia:brightnessUp")'' { locked = true; })
            (bindOpts "XF86MonBrightnessDown" ''hl.dsp.global("caelestia:brightnessDown")'' { locked = true; })

            # Media
            (bindOpts "XF86AudioPlay" ''hl.dsp.global("caelestia:mediaToggle")'' { locked = true; })
            (bindOpts "XF86AudioPause" ''hl.dsp.global("caelestia:mediaToggle")'' { locked = true; })
            (bindOpts "XF86AudioNext" ''hl.dsp.global("caelestia:mediaNext")'' { locked = true; })
            (bindOpts "XF86AudioPrev" ''hl.dsp.global("caelestia:mediaPrev")'' { locked = true; })
            (bindOpts "XF86AudioStop" ''hl.dsp.global("caelestia:mediaStop")'' { locked = true; })

            # Volume
            (bindOpts "XF86AudioRaiseVolume"
              ''hl.dsp.exec_cmd("wpctl set-volume -l 1 @DEFAULT_AUDIO_SINK@ 5%+")''
              {
                locked = true;
                repeating = true;
              }
            )
            (bindOpts "XF86AudioLowerVolume" ''hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-")'' {
              locked = true;
              repeating = true;
            })
            (bindOpts "XF86AudioMute" ''hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle")'' {
              locked = true;
            })
            (bindOpts "XF86AudioMicMute" ''hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle")'' {
              locked = true;
            })

            # Screenshots & clipboard
            (bind "Print" ''hl.dsp.exec_cmd("caelestia screenshot screen -c")'')
            (bind "SUPER + SHIFT + S" ''hl.dsp.exec_cmd("caelestia screenshot region -e")'')
            (bind "SUPER + V" ''hl.dsp.exec_cmd("pkill fuzzel || caelestia clipboard pick")'')

            # Special workspaces / scratchpads
            (bind "SUPER + S" ''hl.dsp.workspace.toggle_special("special")'')
            (bind "SUPER + ALT + S" ''hl.dsp.window.move({ workspace = "special:special" })'')
            (bind "CTRL + SHIFT + Escape" ''hl.dsp.exec_cmd("caelestia toggle sysmon")'')
            (bind "SUPER + M" ''hl.dsp.workspace.toggle_special("music")'')
          ]
          ++ workspaceBinds;
        };

        extraConfig = ''
          local xdg_config = os.getenv("XDG_CONFIG_HOME") or ((os.getenv("HOME") or "") .. "/.config")
          local ok, loaded_scheme = pcall(dofile, xdg_config .. "/hypr/scheme/current.lua")
          local scheme = {
            primary = "9bd0cc",
            onPrimary = "0d4845",
            secondary = "b0ccc9",
            outline = "6d7876",
            onSurfaceVariant = "a2adac",
            surfaceContainer = "131b1a",
            inversePrimary = "336764",
          }
          if ok and type(loaded_scheme) == "table" then
            for k, v in pairs(loaded_scheme) do
              if type(v) == "string" then
                scheme[k] = v
              end
            end
          end

          hl.config({
            general = {
              col = {
                active_border = "rgba(" .. scheme.primary .. "e6)",
                inactive_border = "rgba(" .. scheme.onSurfaceVariant .. "11)",
              },
            },
            decoration = {
              shadow = {
                color = "rgba(" .. scheme.inversePrimary .. "10)",
              },
            },
            misc = {
              background_color = "rgb(" .. scheme.surfaceContainer .. ")",
            },
            group = {
              col = {
                border_active = "rgba(" .. scheme.primary .. "e6)",
                border_inactive = "rgba(" .. scheme.onSurfaceVariant .. "11)",
                border_locked_active = "rgba(" .. scheme.primary .. "e6)",
                border_locked_inactive = "rgba(" .. scheme.onSurfaceVariant .. "11)",
              },
              groupbar = {
                font_family = ${str (config.my.monoFont or "monospace")},
                font_size = 13,
                gradients = true,
                gradient_round_only_edges = false,
                gradient_rounding = 5,
                height = 25,
                indicator_height = 0,
                gaps_in = 3,
                gaps_out = 3,
                text_color = "rgb(" .. scheme.onPrimary .. ")",
                col = {
                  active = "rgba(" .. scheme.primary .. "d4)",
                  inactive = "rgba(" .. scheme.outline .. "d4)",
                  locked_active = "rgba(" .. scheme.primary .. "d4)",
                  locked_inactive = "rgba(" .. scheme.secondary .. "d4)",
                },
              },
            },
          })

          -- Material 3 animation curves
          hl.curve("specialWorkSwitch", { type = "bezier", points = { { 0.05, 0.7 }, { 0.1, 1 } } })
          hl.curve("emphasizedAccel", { type = "bezier", points = { { 0.3, 0 }, { 0.8, 0.15 } } })
          hl.curve("emphasizedDecel", { type = "bezier", points = { { 0.05, 0.7 }, { 0.1, 1 } } })
          hl.curve("standard", { type = "bezier", points = { { 0.2, 0 }, { 0, 1 } } })

          hl.animation({ leaf = "layersIn", enabled = true, speed = 5, bezier = "emphasizedDecel", style = "slide" })
          hl.animation({ leaf = "layersOut", enabled = true, speed = 4, bezier = "emphasizedAccel", style = "slide" })
          hl.animation({ leaf = "fadeLayers", enabled = true, speed = 5, bezier = "standard" })
          hl.animation({ leaf = "windowsIn", enabled = true, speed = 5, bezier = "emphasizedDecel" })
          hl.animation({ leaf = "windowsOut", enabled = true, speed = 3, bezier = "emphasizedAccel" })
          hl.animation({ leaf = "windowsMove", enabled = true, speed = 6, bezier = "standard" })
          hl.animation({ leaf = "workspaces", enabled = true, speed = 5, bezier = "standard" })
          hl.animation({
            leaf = "specialWorkspace",
            enabled = true,
            speed = 4,
            bezier = "specialWorkSwitch",
            style = "slidefadevert 15%",
          })
          hl.animation({ leaf = "fade", enabled = true, speed = 6, bezier = "standard" })
          hl.animation({ leaf = "fadeDim", enabled = true, speed = 6, bezier = "standard" })
          hl.animation({ leaf = "border", enabled = true, speed = 6, bezier = "standard" })

          -- Touchpad gestures
          hl.gesture({ fingers = 4, direction = "horizontal", action = "workspace" })
          hl.gesture({ fingers = 3, direction = "up", action = "special", workspace_name = "special" })
          hl.gesture({ fingers = 3, direction = "down", action = "special", workspace_name = "special" })

          -- Smart workspace rules
          hl.workspace_rule({ workspace = "w[tv1]s[false]", gaps_out = 20 })
          hl.workspace_rule({ workspace = "f[1]s[false]", gaps_out = 20 })

          -- Layer rules
          hl.layer_rule({ match = { namespace = "launcher" }, animation = "popin 80%", blur = true })
          hl.layer_rule({ match = { namespace = "hyprpicker" }, animation = "fade" })
          hl.layer_rule({ match = { namespace = "selection" }, animation = "fade" })
          hl.layer_rule({ match = { namespace = "wayfreeze" }, animation = "fade" })

          -- Window rules
          hl.window_rule({
            match = { class = "^(org\\.pulseaudio\\.pavucontrol|com\\.saivert\\.pwvucontrol|pwvucontrol|pavucontrol)$" },
            float = true,
            center = true,
            size = "(monitor_w*0.6) (monitor_h*0.7)",
          })
          hl.window_rule({
            match = { class = "^(1Password|1password)$" },
            float = true,
            center = true,
          })
          hl.window_rule({
            match = { title = "^Picture(-| )in(-| )[Pp]icture$" },
            float = true,
            pin = true,
            center = true,
            keep_aspect_ratio = true,
          })
          hl.window_rule({
            match = { class = "^btop$" },
            workspace = "special:sysmon",
          })
          hl.window_rule({
            match = { class = "^Alacritty$" },
            opacity = "0.95 0.90",
          })
        '';
      };
    };
  };
}
