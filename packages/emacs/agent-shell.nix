{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  shell-maker,
  acp,
  ...
}:

melpaBuild {
  pname = "agent-shell";
  version = "1.1.21-unstable-2026-12-31";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "agent-shell";
    rev = "eccffa8a024ef92376e855e3725e4848a51607cc";
    sha256 = "sha256-560/CpfiRXpNv5ENPfAO+WD++eGgqSUdfyMyUFrn/WA=";
  };

  packageRequires = [
    shell-maker
    acp
  ];

  recipe = writeText "recipe" ''
    (agent-shell
     :repo "xenodium/agent-shell"
     :fetcher github
     :files ("*.el"))
  '';

  meta = with lib; {
    description = "AI agent shell for Emacs";
    homepage = "https://github.com/xenodium/agent-shell";
    license = licenses.gpl3Only;
    platforms = platforms.all;
  };
}
