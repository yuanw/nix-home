# nix-prefetch-github LispMachineLab lispm-ui --rev <rev>
{
  melpaBuild,
  fetchFromGitHub,
  writeText,
  lib,
  ...
}:
melpaBuild {
  pname = "lispm-ui";
  version = "0.14.5-unstable-2026-12-27";

  src = fetchFromGitHub {
    owner = "LispMachineLab";
    repo = "lispm-ui";
    rev = "14464c20a2358a134305d86e785b09826570b9fb";
    sha256 = "sha256-s4NVG465DQGhMq1DZCbszfiLgVQb7FBnPxwRhHHc4T0=";
  };

  recipe = writeText "recipe" ''
    (lispm-ui
     :repo "LispMachineLab/lispm-ui"
     :fetcher github
     :files ("*.el" "i18n" "icons"))
  '';

  meta = {
    homepage = "https://github.com/LispMachineLab/lispm-ui";
    description = "Classic-style controls, forms, alerts, menus and dialogs for LispM in GNU Emacs";
    license = lib.licenses.agpl3Plus;
    platforms = lib.platforms.all;
  };
}
