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
  version = "1.0.4-unstable-2026-12-13";

  src = fetchFromGitHub {
    owner = "xenodium";
    repo = "agent-shell";
    rev = "8446eaea480c63b2d3211aa526778a5806270d41";
    sha256 = "sha256-+vnO6MNUx0JXX+7Lrq5Lg8Yh4VXnk5WUGXU/Zzq2AVE=";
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
