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
  version = "1.1.7-unstable-2026-12-23";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "agent-shell";
    rev = "f514d2b022195d5e9d8ab8d8f905ac5a9f4e8fb0";
    sha256 = "sha256-/8Y57sYFNQuceVqhrztlWmEQujAbJ/wSw3Xpe4I9/Y4=";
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
