# macOS: BetterDisplay from nixpkgs (pkgs.betterdisplay).
# Replaces the nix-casks bundle so updates track nixpkgs directly; Home Manager
# copies BetterDisplay.app into ~/Applications/Home Manager Apps and this module
# registers that path as a login item when enabled.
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

    startAtLogin = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Register BetterDisplay.app as a macOS login item.";
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username}.home.packages = [ cfg.package ];

    environment.loginItems.items = lib.mkIf (
      cfg.startAtLogin && options ? environment.loginItems.items
    ) (lib.mkAfter [ appPath ]);
  };
}
