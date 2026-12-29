# Shared default-browser settings for macOS integrations (yabai, Emacs, duti).
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.browsers;
  inherit (pkgs.stdenv.hostPlatform) isDarwin;

  appDisplayNames = {
    librewolf = "LibreWolf";
    chromium = "Chromium";
    ladybird = "Ladybird";
    safari = "Safari";
  };

  # Safari has no module of its own, so `or null' covers the missing subtree.
  pkgFor = browser: config.modules.browsers.${browser}.pkg or null;

  darwinAppName = appDisplayNames.${cfg.defaultBrowser};

  darwinOpenTarget =
    if !isDarwin then
      null
    else if cfg.defaultBrowser == "safari" then
      "Safari"
    else
      let
        pkg = pkgFor cfg.defaultBrowser;
      in
      if pkg == null then
        "/Applications/Nix Casks/${darwinAppName}.app"
      else
        "${config.my.homeDirectory}/Applications/Home Manager Apps/${darwinAppName}.app";

  darwinLaunchCmd = lib.mkIf isDarwin "open -n -a \"${darwinOpenTarget}\"";
in
{
  options.modules.browsers = {
    defaultBrowser = lib.mkOption {
      type = lib.types.enum [
        "librewolf"
        "chromium"
        "ladybird"
        "safari"
      ];
      default = "librewolf";
      description = ''
        Default GUI browser for macOS integrations: yabai launcher, Emacs
        browse-url, and `defaultbrowser` registration via librewolf-home.
      '';
    };

    darwinAppName = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      readOnly = true;
      visible = false;
    };

    darwinOpenTarget = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      readOnly = true;
      visible = false;
    };

    darwinLaunchCmd = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      readOnly = true;
      visible = false;
    };

    defaultbrowserCliName = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      visible = false;
    };
  };

  config = {
    assertions = [
      {
        assertion =
          cfg.defaultBrowser == "safari" || (config.modules.browsers.${cfg.defaultBrowser}.enable or false);
        message = "modules.browsers.defaultBrowser is `${cfg.defaultBrowser}` but that browser is not enabled.";
      }
    ];

    modules.browsers = {
      inherit darwinAppName darwinOpenTarget darwinLaunchCmd;
      defaultbrowserCliName = cfg.defaultBrowser;
    };

    # nixpkgs LibreWolf wraps Contents/MacOS/librewolf in bash; Launch Services
    # then drops GURL for the already-running app. macos_packages.nix puts a
    # PATH shadow of `open` (and `open-url`) that uses AppleScript `open
    # location`. $BROWSER=open so CLI tools that spawn the browser go through
    # that shadow. Absolute `/usr/bin/open` and NSWorkspace still hit LibreWolf
    # directly — those need a LibreWolf packaging fix, not PATH.
    # Setting BROWSER also stops Rex from injecting rex-open in local terminals;
    # for a remote Rex server that needs client-side opens, unset BROWSER there.
    home-manager.users.${config.my.username} = lib.mkIf isDarwin {
      home.sessionVariables.BROWSER = "open";
    };
  };
}
