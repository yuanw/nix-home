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

  # Jellyfin is pinned to 10.11.x because the Open Subtitles plugin installed in
  # ./configuration.nix is the 24.0.0.0 build for the 10.11 ABI — 25.x targets
  # jellyfin 12 and failed to load the way TheTVDB did. Unpin together with a
  # plugin bump, in one change, and re-check the two meta.json targetAbi values.
  # Leave jellyfin-ffmpeg on unstable so its glibc matches /run/opengl-driver's
  # radeonsi_drv_video.so (VAAPI dlopen fails across glibc 2.42 vs 2.43).
  nixpkgs.overlays = [
    (_final: prev: {
      inherit (inputs.nixpkgs-stable.legacyPackages.${prev.stdenv.hostPlatform.system})
        jellyfin
        jellyfin-web
        ;
    })
  ];
}
