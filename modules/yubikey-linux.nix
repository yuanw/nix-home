# NixOS half of modules/yubikey.nix: udev rules for non-root USB HID/FIDO2
# access, `pamu2fcfg` on PATH, and optional `security.pam.u2f` wiring.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.modules.yubikey;
in
{
  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        services.udev.packages = with pkgs; [
          libu2f-host
          yubikey-personalization
        ];

        environment.systemPackages = [ pkgs.pam_u2f ];
      }

      (lib.mkIf cfg.pamU2f.enable {
        security.pam.u2f = {
          enable = true;
          control = cfg.pamU2f.control;
          settings.cue = cfg.pamU2f.cue;
        };

        security.pam.services = lib.genAttrs cfg.pamU2f.services (_: {
          u2fAuth = true;
        });
      })
    ]
  );
}
