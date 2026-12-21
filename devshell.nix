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
        SOPS_PGP_FP = "A3EF55D2AFA1B5A0A7E470DFE7118BAD4C1E4ED0";
        buildInputs = with pkgs; [
          inputs'.clan-core.packages.clan-cli
          nix-diff
          nix-tree
          dive
          treefmt
          lego
          just
          git
          yubikey-manager
        ];
        inputsFrom = [
          config.treefmt.build.devShell
          config.pre-commit.devShell
        ];
      };
    };
}
