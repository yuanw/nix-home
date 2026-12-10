{ ... }:
{
  perSystem =
    {
      config,
      inputs',
      pkgs,
      ...
    }:
    {
      devShells.default = pkgs.mkShell {
        buildInputs = with pkgs; [
          inputs'.clan-core.packages.clan-cli
          nix-diff
          nix-tree
          dive
          treefmt
          lego
          just
          git
        ];
        inputsFrom = [
          config.treefmt.build.devShell
          config.pre-commit.devShell
        ];
      };
    };
}
