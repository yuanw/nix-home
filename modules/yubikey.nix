# YubiKey / FIDO2 security key tooling and non-destructive SSH config.
#
# Installs Nix's FIDO2-enabled `openssh` and `yubikey-manager` (`ykman`) in the
# user profile (`home.packages`): on macOS, Apple's `/usr/bin/ssh` is built
# without FIDO2 support, while keeping `openssh` in the user profile leaves
# root's `nix-daemon` (`ssh-ng://` builders in hosts/mist.nix) untouched.
#
# SSH client settings land in `~/.ssh/config.d/yubikey.conf` instead of taking
# over `~/.ssh/config` via `programs.ssh`, so existing hand-edited Host entries
# are preserved. Add `Include config.d/*` at the end of `~/.ssh/config` once.
#
# NixOS-specific udev rules and optional `pam_u2f` live in modules/yubikey-linux.nix
# (darwin does not declare `services.udev` or `security.pam.u2f`).
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.modules.yubikey;

  sshDropInLines =
    lib.optionals cfg.sshControlMaster.enable [
      "  ControlMaster auto"
      "  ControlPath ~/.ssh/cm-%C"
      "  ControlPersist ${cfg.sshControlMaster.persist}"
    ]
    ++ map (path: "  IdentityFile ${path}") cfg.sshIdentityFiles;
in
{
  options.modules.yubikey = {
    enable = lib.mkEnableOption "YubiKey / FIDO2 security key tooling and SSH config";

    sshIdentityFiles = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [
        "~/.ssh/id_ed25519_sk_1"
        "~/.ssh/id_ed25519_sk_2"
      ];
      description = "FIDO2 SSH identity files added to `~/.ssh/config.d/yubikey.conf`.";
    };

    sshControlMaster = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Reuse SSH connections via ControlMaster so repeated commands do not require a YubiKey touch each time.";
      };

      persist = lib.mkOption {
        type = lib.types.str;
        default = "10m";
        description = "Duration for SSH `ControlPersist`.";
      };
    };

    pamU2f = {
      enable = lib.mkEnableOption "FIDO2 U2F authentication via PAM (NixOS only)";

      control = lib.mkOption {
        type = lib.types.enum [
          "sufficient"
          "required"
        ];
        default = "sufficient";
        description = "PAM control flag for `pam_u2f` (`sufficient` falls back to password; `required` enforces 2FA).";
      };

      cue = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Print a prompt (`Please touch the device.`) when waiting for a YubiKey touch.";
      };

      services = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [
          "sudo"
          "login"
        ];
        description = "NixOS PAM services to enable `u2fAuth` on.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username} = {
      home.packages = with pkgs; [
        openssh_10_7
        yubikey-manager
      ];

      home.file.".ssh/config.d/yubikey.conf" = lib.mkIf (sshDropInLines != [ ]) {
        text = ''
          # Managed by Nix (modules/yubikey.nix).
          # Enable by adding `Include config.d/*` to ~/.ssh/config.
          Host *
          ${lib.concatStringsSep "\n" sshDropInLines}
        '';
      };
    };
  };
}
