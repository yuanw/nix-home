# geb — typed effectful Strange Loop agent (Lean 4 kernel + Blood runtime + geb-org.el).
{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.modules.geb;
  system = pkgs.stdenv.hostPlatform.system;
in
{
  options.modules.geb = {
    enable = lib.mkEnableOption "geb (typed effectful Strange Loop agent)";

    package = lib.mkOption {
      type = lib.types.package;
      default = inputs.geb.packages.${system}.geb;
      description = "Which geb bundle package (geb-kernel, geb-runtime, geb-org.el) to install.";
    };

    emacsIntegration = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Expose geb-org.el under $XDG_CONFIG_HOME/geb/emacs/geb-org.el for Emacs.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username} = {
      home.packages = [ cfg.package ];

      xdg.configFile."geb/emacs/geb-org.el" = lib.mkIf cfg.emacsIntegration {
        source = "${cfg.package}/share/emacs/site-lisp/geb-org.el";
      };
    };
  };
}
