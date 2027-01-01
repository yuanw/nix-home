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

      programs.caelestia = {
        enable = true;
        systemd.enable = true;
        settings = lib.recursiveUpdate {
          general.apps = {
            terminal = [ cfg.terminal ];
            audio = [ "pwvucontrol" ];
            playback = [ "mpv" ];
          };
        } cfg.shellSettings;
        cli = {
          enable = true;
          settings = cfg.cliSettings;
        };
      };

      home.file = {
        "Pictures/Wallpapers/haskell-red-noise.png".source = ../../pictures/haskell-red-noise.png;
        "Pictures/Wallpapers/nix-wallpaper-dracula.png".source = ../../pictures/nix-wallpaper-dracula.png;
        "Pictures/Wallpapers/mountains-clouds-landscape-4k-d6-3840x2400.jpg".source =
          ../../pictures/mountains-clouds-landscape-4k-d6-3840x2400.jpg;
      };

      home.packages = with pkgs; [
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
          name = "dracula-theme";
          package = pkgs.dracula-theme;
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
              gaps_in = 5;
              gaps_out = 10;
              border_size = 2;
              resize_on_border = true;
              allow_tearing = false;
              layout = "dwindle";
            };

            decoration = {
              rounding = 10;
              rounding_power = 2;
              blur = {
                enabled = true;
                size = 3;
                passes = 2;
                vibrancy = 0.1696;
              };
              shadow = {
                enabled = true;
                range = 4;
                render_power = 3;
              };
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
          ]
          ++ workspaceBinds;
        };
      };
    };
  };
}
