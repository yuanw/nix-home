{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  ...
}:

melpaBuild {
  pname = "acp";
  version = "0.21.1-unstable-2026-12-11";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "acp.el";
    rev = "d88257acea098a4777366a42c177a27f0b2ca103";
    sha256 = "sha256-4uxNOlRaLmL+pNKMLEASBwobO2AKmwF+0R6IroBJdNk=";
  };

  packageRequires = [ ];

  recipe = writeText "recipe" ''
    (acp
     :repo "xenodium/acp.el"
     :fetcher github
     :files ("*.el"))
  '';

  meta = with lib; {
    description = "An ACP (Agent Client Protocol) implementation in Emacs lisp";
    homepage = "https://github.com/xenodium/acp.el";
    license = licenses.gpl3Only;
    platforms = platforms.all;
  };
}
