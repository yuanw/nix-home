# nix-prefetch-github helheim-emacs hel-collection --rev <rev>
{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  hel,
  dash,
  ...
}:

let
  version = "0.2.0-unstable-2026-12-26";
  rev = "1d8b7a6134b62f24794592b787e5ee00e0fcac11";
in

melpaBuild {
  pname = "hel-collection";
  inherit version;

  src = fetchFromGitHub {
    owner = "helheim-emacs";
    repo = "hel-collection";
    inherit rev;
    hash = "sha256-j4MtSLKoYSP7aUYWIJSgyN7RxHs9OknW9RHrS6+oH4s=";
  };

  packageRequires = [
    hel
    dash
  ];

  recipe = writeText "recipe" ''
    (hel-collection
     :repo "helheim-emacs/hel-collection"
     :fetcher github
     :files ("hel-collection.el" "modes"))
  '';

  meta = with lib; {
    description = "Hel keybindings for third-party Emacs packages";
    homepage = "https://github.com/helheim-emacs/hel-collection";
    license = licenses.gpl3Only;
    platforms = platforms.all;
  };
}
