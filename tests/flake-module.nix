{ ... }:
{
  perSystem =
    { pkgs, ... }:
    {
      checks.mergetools = pkgs.callPackage ./mergetools.nix { };
      checks.omniwm-displays = pkgs.callPackage ./omniwm-displays.nix { };
      checks.github-widget = pkgs.callPackage ./github-widget.nix { };
      checks.transcribe = pkgs.callPackage ./transcribe.nix { };
    };
}
