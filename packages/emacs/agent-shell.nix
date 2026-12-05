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
  version = "0.99.7-unstable-2026-12-05";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "agent-shell";
    rev = "ec27517ba51f84eec58ef10de7cf5ae7d499c0f5";
    sha256 = "sha256-17mpX9GgkZiGJ4IHKQswmKhpsSs97rE9cCmjPi9c8Ak=";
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
