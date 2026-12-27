# nix-prefetch-github LispMachineLab lispm-agent --rev <rev>
{
  melpaBuild,
  fetchFromGitHub,
  writeText,
  lib,

  # Elisp dependencies
  mcp,
  eat,
  lispm-ui,
  lispm-auth,
  lispm-kernel,
  ...
}:
melpaBuild {
  pname = "lispm-agent";
  version = "0.30.0-unstable-2026-12-27";

  src = fetchFromGitHub {
    owner = "LispMachineLab";
    repo = "lispm-agent";
    rev = "e81571c5751e0ccdcdf47b63de0c3308e33b43e5";
    sha256 = "sha256-/oiedBLLHMi7QOp/scJyZ1o5nhayaarCG8xx2KO7ju4=";
  };

  # Package-Requires: ((emacs "30.1") (mcp "0.1") (eat "0.9") (lispm-ui "0.14.4") (lispm-auth "0.2.12") (lispm-kernel "0.11.2"))
  packageRequires = [
    mcp
    eat
    lispm-ui
    lispm-auth
    lispm-kernel
  ];

  recipe = writeText "recipe" ''
    (lispm-agent
     :repo "LispMachineLab/lispm-agent"
     :fetcher github
     :files ("lisp/*.el" "assets" "i18n" "skills"))
  '';

  meta = {
    homepage = "https://github.com/LispMachineLab/lispm-agent";
    description = "Emacs-native AI coding agents inside GNU Emacs";
    license = lib.licenses.agpl3Plus;
    platforms = lib.platforms.all;
  };
}
