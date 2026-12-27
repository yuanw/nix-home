# nix-prefetch-github LispMachineLab lispm-auth --rev <rev>
{
  melpaBuild,
  fetchFromGitHub,
  writeText,
  lib,
  ...
}:
melpaBuild {
  pname = "lispm-auth";
  version = "0.2.12-unstable-2026-12-27";

  src = fetchFromGitHub {
    owner = "LispMachineLab";
    repo = "lispm-auth";
    rev = "2da98a257ac8f70befaf1c19018d6174b116438d";
    sha256 = "sha256-gGylo2D7RMRO0sz/J/yr5+AZlnl6mxRks+oxONW+YNc=";
  };

  recipe = writeText "recipe" ''
    (lispm-auth
     :repo "LispMachineLab/lispm-auth"
     :fetcher github
     :files ("*.el" "images"))
  '';

  meta = {
    homepage = "https://github.com/LispMachineLab/lispm-auth";
    description = "Encrypted key store for LispM";
    license = lib.licenses.agpl3Plus;
    platforms = lib.platforms.all;
  };
}
