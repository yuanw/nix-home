{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.wm.xmonad;
  xmonad-env = pkgs.haskellPackages.ghcWithHoogle (
    hp: with hp; [
      xmobar
      xmonad
      xmonad-contrib
      xmonad-extras
    ]
  );
  extra = ''
    ${pkgs.feh}/bin/feh --bg-fill --no-fehbg ~/.config/wallpapers/haskell-red-noise.png
  '';
in
{
  options.modules.wm.xmonad = {
    enable = mkEnableOption "xmonad";
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = !config.modules.wm.caelestia.enable;
        message = "modules.wm.xmonad and modules.wm.caelestia cannot both be enabled.";
      }
    ];

    services.xserver = {
      enable = true;
      autorun = true;
      autoRepeatDelay = 200;
      autoRepeatInterval = 25;
    };

    services.dbus = {
      enable = true;
      packages = [ pkgs.dconf ];
    };

    networking.networkmanager = {
      enable = true;
    };
    programs.dconf.enable = true;
    programs.i3lock.enable = true;
    services.upower.enable = true;
    services.xserver.windowManager.xmonad = {
      enable = true;
      enableContribAndExtras = true;
    };
    services.libinput.touchpad.disableWhileTyping = true;
    services.libinput = {
      enable = true;
    };

    services.udisks2.enable = true;
    services.blueman.enable = true;
    services.displayManager.defaultSession = "none+xmonad";
    services.xserver.displayManager = {
      # defaultSession = "none+xmonad";
      lightdm.greeters.mini = {
        enable = false;
        user = "${config.my.username}";
        extraConfig = ''
          [greeter-theme]
          background-image = "";
          background-color = "#0C0F12"
          text-color = "#ff79c6"
          password-background-color = "#1E2029"
          window-color = "#181a23"
          border-color = "#bd93f9"
        '';
      };
    };
    # https://nixos.wiki/wiki/Extend_NixOS
    # https://www.freedesktop.org/software/systemd/man/systemd.service.html
    #systemd.user.services.flashfocus = {

    #  description = "flashfocus";
    #   after = [ "graphical-session-pre.target" ];

    #   wantedBy = [ "graphical-session.target" ];

    #   serviceConfig = {
    #     Type = "forking";
    #     User = "yuanw";
    #     ExecStart = ''${pkgs.flashfocus}/flashfocus'';
    #   };
    #  };

    home-manager.users.${config.my.username} = {
      home.pointerCursor = {
        name = "Vanilla-DMZ-AA";
        package = pkgs.vanilla-dmz;
        size = 48;
        x11.enable = true;
      };
      home.packages = [
        xmonad-env
        pkgs.libnotify
        pkgs.stalonetray
        pkgs.autorandr
        pkgs.dzen2
        pkgs.scrot
        pkgs.xdotool
        pkgs.xwininfo
        pkgs.find-cursor
        pkgs.gxmessage
        (pkgs.writeShellScriptBin "autorandr-load-home" ''
          #
          # load autorandr home profile
          #
          xrandr --auto
          autorandr horizontal
          autorandr home
        '')
        #  pkgs.flashfocus
      ];

      # services.caffeine.enable = true;
      # blueman-applet autostarts via its own D-Bus service and .desktop file
      # Broken: HM wraps the service with a duplicate ExecStart=.
      # services.blueman-applet.enable = true;
      services.network-manager-applet.enable = true;
      services.dunst.enable = true;
      #https://www.jwz.org/xscreensaver/man1.html
      services.xscreensaver = {
        enable = true;
        settings = {
          lock = true;
          fade = false;
          dpmsEnabled = true;
          dpmsQuickOff = true;
          timeout = "0:05:00";
          dpmsStandby = "0:05:00";
          dpmsSuspend = "0:05:00";
          dpmsOff = "0:10:00";
          mode = "blank";
          #selected = "-1";
        };
      };
      # services.betterlockscreen.enable = true;
      services.pasystray.enable = true;
      services.udiskie = {
        enable = true;
        tray = "auto";
      };
      services.picom = {
        enable = true;
        settings = {
          detect-client-opacity = true;
        };
      };
      services.gnome-keyring.enable = true;
      # trayer is gone from nixpkgs: pkgs/top-level/aliases.nix throws for it
      # since 2026-10-07 ("depended on the deprecated GTK2 engine") and there is
      # no GTK3 variant to move to.  The alternative on main pins trayer to
      # nixpkgs-stable, whose own comment calls that temporary and names this as
      # the fix, so stalonetray wins: an X11 XEmbed tray host with no GTK
      # dependency, already in modules/linux_packages.nix.  The tray is not
      # decorative here -- services.pasystray and blueman-applet both need a
      # host.  trayer's edge=top/align=right/width=10/height=36/tint map to
      # geometry, grow_gravity, slot_size and background.
      services.stalonetray = {
        enable = true;
        config = {
          geometry = "10x1-0+0";
          slot_size = 36;
          icon_size = 30;
          background = "#5f5f5f";
          transparent = true;
          sticky = true;
          below = true;
          decorations = null;
          grow_gravity = "NORTH_EAST";
        };
      };
      xresources.properties = {
        "Xft.dpi" = 180;
        "Xft.autohint" = 0;
        "Xft.hintstyle" = "hintfull";
        "Xft.hinting" = 1;
        "Xft.antialias" = 1;
        "Xft.rgba" = "rgb";
        "Xcursor*theme" = "Vanilla-DMZ-AA";
        "Xcursor*size" = 48;
      };

      gtk = {
        enable = true;
        theme = {
          name = "dracula-theme";
          package = pkgs.dracula-theme;
        };
        cursorTheme = {
          name = "Vanilla-DMZ-AA";
          package = pkgs.vanilla-dmz;
          size = 48;
        };
      };
      xsession = {
        enable = true;
        initExtra = extra;
        windowManager.xmonad = {
          enable = true;
          enableContribAndExtras = true;
          config = ../../packages/xmonad/xmonad.hs;
        };
      };
      programs.eww = {
        enable = false;
        yuckConfig = builtins.readFile ./eww/eww.yuck;
        scssConfig = builtins.readFile ./eww/eww.scss;
      };
      programs.xmobar = {
        enable = true;
        extraConfig = ''
          Config { overrideRedirect = False
                 , font     = "xft:iosevka-12"
                 , bgColor  = "#5f5f5f"
                 , fgColor  = "#f8f8f2"
                 , position = TopSize L 90 36
                 , commands = [
                               Run Cpu
                                  [ "-L", "3"
                                  , "-H", "50"
                                  , "--high"  , "red"
                                  , "--normal", "green"
                                  ] 10
                              , Run Alsa "default" "Master"
                                  [ "--template", "<volumestatus>"
                                  , "--suffix"  , "True"
                                  , "--"
                                  , "--on", ""
                                  ]
                              , Run Memory ["--template", "Mem: <usedratio>%"] 10
                              , Run Swap [] 10
                              , Run DiskU [("/", "<fn=1>\xf0c7</fn>  hdd: <free> free")] [] 60
                              , Run Date "%a %Y-%m-%d <fc=#8be9fd>%H:%M</fc>" "date" 10
                              , Run XMonadLog
                              ]
                 , sepChar  = "%"
                 , alignSep = "}{"
                 , template = "%XMonadLog% }{ %alsa:default:Master% | %cpu% | %memory% * %swap% *  %disku% | %date% "
                 }
        '';
      };
    };
  };
}
