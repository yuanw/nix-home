# Common NixOS baseline for Clan-managed servers (tagged `server` in hosts/clan.nix).
{
  inputs,
  lib,
  pkgs,
  ...
}:

{
  imports = [
    inputs.disko.nixosModules.disko
    inputs.agenix.nixosModules.default
    ./beszel.nix
    ./scrutiny.nix
  ];

  nixpkgs.overlays = [
    (import ../packages)
  ];

  # ─── Bootloader ─────────────────────────────────────────────────────
  boot.loader.systemd-boot.enable = lib.mkDefault true;
  boot.loader.efi.canTouchEfiVariables = lib.mkDefault true;
  boot.loader.systemd-boot.configurationLimit = lib.mkDefault 10;

  # ─── Time zone / locale ─────────────────────────────────────────────
  time.timeZone = lib.mkDefault "America/Regina";
  i18n.defaultLocale = lib.mkDefault "en_US.UTF-8";

  # ─── Sudo & SSH ─────────────────────────────────────────────────────
  security.sudo.wheelNeedsPassword = lib.mkDefault false;

  services.openssh = {
    enable = lib.mkDefault true;
    package = lib.mkDefault pkgs.openssh_10_7;
    settings = {
      PermitRootLogin = lib.mkDefault "no";
      PasswordAuthentication = lib.mkDefault false;
    };
  };

  # ─── mDNS (Avahi) ───────────────────────────────────────────────────
  services.avahi.enable = lib.mkDefault true;

  # ─── Telemetry agents ───────────────────────────────────────────────
  my.beszel.agent.enable = lib.mkDefault true;
  my.scrutiny.collector.enable = lib.mkDefault true;

  # ─── Nix ────────────────────────────────────────────────────────────
  nix.settings = {
    experimental-features = [
      "nix-command"
      "flakes"
    ];
    auto-optimise-store = lib.mkDefault true;
    trusted-users = [
      "root"
      "yuan"
    ];
  };

  # ─── Base CLI packages ──────────────────────────────────────────────
  environment.systemPackages = with pkgs; [
    curl
    git
    htop
    pciutils
    tmux
    tree
    vim
    wget
  ];
}
