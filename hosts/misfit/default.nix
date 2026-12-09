{
  inputs,
  ...
}:
{
  imports = [
    inputs.disko.nixosModules.disko
    inputs.agenix.nixosModules.default
    inputs.nixflix.nixosModules.default
    inputs.impermanence.nixosModules.impermanence
    ../../modules/isponsorblocktv.nix
    ../../modules/healthsave-observatory.nix
    ../../modules/beszel.nix
    ../../modules/caddy.nix
    # misfit never imports myModules.common, so the LAN cache consumer has to be
    # imported here (docs/harmonia-build-hub.org Phase 2, finding 3).
    ../../modules/services/cache/consumer.nix
    ./configuration.nix
  ];

  # colmena deployment configuration
  deployment = {
    # `misfit.local` is dead: misfit never answers for its own .local name
    # (avahi-resolve on misfit itself times out), so ssh-ng dies with
    # "stream ended unexpectedly" and the build dangles.  Use the DHCP name,
    # which is what `ssh misfit` resolves to.
    targetHost = "misfit";
    targetUser = "yuan";
    # This control box is aarch64-darwin and has no x86_64-linux builder, so
    # build the closure on misfit itself.
    buildOnTarget = true;
  };

  # Jellyfin is pinned to 10.11.x because the Open Subtitles plugin installed in
  # ./configuration.nix is the 24.0.0.0 build for the 10.11 ABI — 25.x targets
  # jellyfin 12 and failed to load the way TheTVDB did. Unpin together with a
  # plugin bump, in one change, and re-check the two meta.json targetAbi values.
  nixpkgs.overlays = [
    (_final: prev: {
      inherit (inputs.nixpkgs-stable.legacyPackages.${prev.stdenv.hostPlatform.system})
        jellyfin
        jellyfin-web
        jellyfin-ffmpeg
        ;
    })
  ];
}
