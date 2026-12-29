{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.dev.blood;
in
{
  options.modules.dev.blood = {
    enable = lib.mkEnableOption "blood";
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username} = {
      home.packages = [
        pkgs.blood
      ];
    };
  };
}
