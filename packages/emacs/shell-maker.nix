{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  ...
}:

melpaBuild {
  pname = "shell-maker";
  version = "0.98.9-unstable-2026-12-30";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "shell-maker";
    rev = "09db521f783329acdbcc742f25bfcd09dad42a3d";
    sha256 = "sha256-bLhdh+tXHInXyS82Irul13+U3TA1x4XIqMDjx8PAybs=";
  };

  packageRequires = [ ];

  recipe = writeText "recipe" ''
    (shell-maker
     :repo "xenodium/shell-maker"
     :fetcher github
     :files ("*.el"))
  '';

  meta = with lib; {
    description = "A shell maker library for Emacs";
    homepage = "https://github.com/xenodium/shell-maker";
    license = licenses.gpl3Only;
    platforms = platforms.all;
  };
}
