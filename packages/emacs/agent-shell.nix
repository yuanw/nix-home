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
  version = "1.0.8-unstable-2026-12-17";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "agent-shell";
    rev = "439f06176ce7429fd29405fa7766b8fddaeecce7";
    sha256 = "sha256-FHlFqM0fyYExUHDupFx/QNWhy88lsuVoawnWgZa/lJ0=";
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
