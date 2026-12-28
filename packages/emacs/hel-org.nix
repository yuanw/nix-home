# nix-prefetch-github helheim-emacs hel-org --rev <rev>
{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  hel,
  org,
  dash,
  ...
}:

let
  version = "0.10.0-unstable-2026-07-09";
  rev = "3d7dc4e4e05533f319a05da17d8defe36d6b35b7";
in

melpaBuild {
  pname = "hel-org";
  inherit version;

  src = fetchFromGitHub {
    owner = "helheim-emacs";
    repo = "hel-org";
    inherit rev;
    hash = "sha256-73128sCRot/B//mqZ9gRJa25a57S+T/Wg2QQlYbtUOU=";
  };

  packageRequires = [
    hel
    org
    dash
  ];

  recipe = writeText "recipe" ''
    (hel-org
     :repo "helheim-emacs/hel-org"
     :fetcher github
     :files ("*.el"))
  '';

  meta = with lib; {
    description = "Hel integration with Org-mode";
    homepage = "https://github.com/helheim-emacs/hel-org";
    license = licenses.gpl3Only;
    platforms = platforms.all;
  };
}
