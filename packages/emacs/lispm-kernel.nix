# nix-prefetch-github LispMachineLab lispm-kernel --rev <rev>
{
  melpaBuild,
  fetchFromGitHub,
  writeText,
  lib,
  ...
}:
melpaBuild {
  pname = "lispm-kernel";
  version = "0.11.3-unstable-2026-12-27";

  src = fetchFromGitHub {
    owner = "LispMachineLab";
    repo = "lispm-kernel";
    rev = "e1ca2272d5798a86d143a8573702d1730d16da51";
    sha256 = "sha256-eGkjfgcNTrvrZpVUDQ0Ve0SuQ9tODwgcQBqUDDWU3Bc=";
  };

  recipe = writeText "recipe" ''
    (lispm-kernel
     :repo "LispMachineLab/lispm-kernel"
     :fetcher github
     :files ("lisp/*.el" "lisp/*.eld"))
  '';

  meta = {
    homepage = "https://github.com/LispMachineLab/lispm-kernel";
    description = "Emacs Lisp client and runtime primitives for LispM Kernel";
    license = lib.licenses.agpl3Plus;
    platforms = lib.platforms.all;
  };
}
