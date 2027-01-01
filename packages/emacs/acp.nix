{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  ...
}:

melpaBuild {
  pname = "acp";
  version = "0.22.1-unstable-2026-12-31";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "acp.el";
    rev = "12aed56003558b0741a76c0a6636db7de55ba360";
    sha256 = "sha256-zBEt0lIG+GUp6OMYajGY04smRLLfFe6badNL8AU/VsY=";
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
