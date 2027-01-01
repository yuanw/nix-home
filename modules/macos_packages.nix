{ pkgs, ... }:

with pkgs;
[
  # Nix OpenSSH (10.7+) for PQ algorithms (ssh-mldsa44-ed25519) and FIDO2;
  # Apple's /usr/bin/ssh is older (10.3p1) and lacks FIDO2. Keeping it in
  # home.packages leaves root's nix-daemon (ssh-ng:// builders) untouched.
  openssh_10_7
  pinentry_mac
  bandcamp-dl
  ffmpeg
  duti
  slackdump
  defaultbrowser
  install-fonts
  smartmontools
  # macOS has no `timeout`, and coreutils-prefixed (modules/packages.nix) only
  # names it gtimeout. Unprefixed coreutils would shadow BSD ls/date/du.
  (writeShellScriptBin "timeout" ''exec ${coreutils}/bin/timeout "$@"'')
  # LibreWolf's nix wrapper breaks URL handoff; provides PATH `open` + `open-url`
  # that use AppleScript `open location` for http(s) (see packages/macos-open-url.nix).
  (callPackage ../packages/macos-open-url.nix { })
  #sbcl
  #calibre_mac
]
