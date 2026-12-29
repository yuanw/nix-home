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
  # Track develop until 2.0 lands on main (pairs with hel develop).
  version = "2.0.0-unstable-2026-12-23";
  rev = "5845b253892b87958c7701151575ad8175528cc3";
in

melpaBuild {
  pname = "hel-org";
  inherit version;

  src = fetchFromGitHub {
    owner = "helheim-emacs";
    repo = "hel-org";
    inherit rev;
    hash = "sha256-OTmJoEYnknTMDxx1BXd41x/Noj8TBQ4GHk/dqyBiTb0=";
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
