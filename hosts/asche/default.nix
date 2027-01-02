{
  config,
  inputs,
  pkgs,
  ...
}:

{
  imports = [
    inputs.self.myModules.common
    inputs.self.myModules.linux
    inputs.nixos-hardware.nixosModules.dell-xps-13-9300
    ../../modules/isponsorblocktv.nix

    ./configuration.nix
  ];

  my = {
    username = "yuanw";
    name = "Yuan Wang";
    email = "me@yuanwang.ca";
    hostname = "asche";
    gpgKey = "BF2ADAA2A98F45E7";
    homeDirectory = "/home/yuanw";
    font = "PragmataPro Liga";
    monoFont = "PragmataPro Mono Liga";
    # asche travels and silver has no tailscale (D2 in
    # docs/harmonia-build-hub.org), so it cannot sit at Harmonia's advertised
    # Priority 10 ahead of cache.nixos.org: off-LAN every lookup would pay the
    # connect-timeout first.  At priority 60 the public cache is tried first and
    # silver's 5 s timeout is only paid on paths the public cache does not have,
    # which is what makes it safe to leave on permanently.
    silver-cache.enable = true;
    silver-cache.url = "http://silver.lan:5000?priority=60";
  };
  home-manager.users.${config.my.username} = {
    home.file = {
      ".config/pass-git-helper/git-pass-mapping.ini".text = ''
        [github.com*]
        target=github
      '';
    };
    home.packages = with pkgs; [ iperf ];
    programs = {
      password-store = {
        enable = true;
        package = pkgs.pass.override { gnupg = pkgs.gnupg_25_experimental; };
      };
      git.settings = {
        github.user = "yuanw";
      };
    };
  };

  services.openssh = {
    enable = true;
    package = pkgs.openssh_10_7;
  };

  # asche is the Phase 5.5 throughput peer on the lab link, so mist needs to drive it
  # without a password prompt. Same key dgx-spark already trusts; nothing else on this
  # host declared authorizedKeys, so this adds rather than replaces.
  users.users.${config.my.username}.openssh.authorizedKeys.keys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHUg80LmE2cirl2gPfmShkWZh68eIvlD6Uc3swGfcAwY me@yuanwang.ca"
  ];

  modules = {
    mics-skills.enable = true;
    antigravity-cli = {
      enable = true;
    };
    pi.enable = true;
    antigravity-cli.enable = true;
    secrets.agenix = {
      enable = true;
    };
    dev = {
      agda.enable = true;
      racket.enable = true;
      haskell.enable = false;
      python.enable = true;
    };
    editors.emacs = {
      enable = true;
      #pkg = pkgs.emacs-unstable;
    };
    rex.enable = true;
    tmux.enable = true;
    terminal.enable = true;
    typing.enable = true;
    yubikey.enable = true;
    wm.caelestia = {
      enable = true;
      monitors = [
        {
          output = "eDP-1";
          mode = "3840x2400@59.99";
          position = "0x0";
          scale = 2;
        }
        {
          output = "desc:LG Electronics LG HDR 4K";
          mode = "3840x2160@60.00";
          position = "1920x0";
          scale = 2;
        }
      ];
    };
    browsers.librewolf.enable = true;
    browsers.tor.enable = true;
  };
}
