# Managed SSH client host entries (drop-in under ~/.ssh/config.d/).
#
# Uses a numeric prefix (`10-fleet.conf`) so specific Host blocks are evaluated
# before `yubikey.conf`'s `Host *` (OpenSSH uses first-match-wins for options
# and tries IdentityFile entries in order). Requires `Include config.d/*` in
# `~/.ssh/config`.
{ ... }:
{
  home.file.".ssh/config.d/10-fleet.conf".text = ''
    # Managed by Nix (modules/home/ssh.nix).

    Host edge 100.84.232.77
      HostName 100.84.232.77
      User yuan
      IdentityFile ~/.ssh/id_mldsa87_p384
      IdentitiesOnly yes
      PubkeyAcceptedAlgorithms ^ssh-mldsa87-p384

    Host misfit misfit.lan
      User yuan

    Host silver silver.lan
      HostName silver.lan
      User yuanw

    Host dgx-spark
      User yuanw

    Host asche
      User yuanw
  '';
}
