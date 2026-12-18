{
  lib,
  nodejs,
  buildNpmPackage,
  fetchFromGitHub,
}:
buildNpmPackage rec {
  pname = "pi-acp";
  version = "0.0.36-unstable-2026-12-17";

  src = fetchFromGitHub {
    owner = "svkozak";
    repo = "pi-acp";
    rev = "47dacdf96ea6dde58007ce21dcbacf03bab2abd4";
    hash = "sha256-f3W6nXnFtsvpuf8ejE+4PvCLPygYF17Nw8xq7Pj9Fkk=";
  };

  npmDepsHash = "sha256-PHw235mis2ipvjLQqbYuAnYhS6+7XxxMCN77nRh4REg=";

  npmFlags = [
    "--ignore-scripts"
  ];

  makeWrapperArgs = [ "--prefix PATH : ${lib.makeBinPath [ nodejs ]}" ];

  doInstallCheck = false;

  meta = with lib; {
    description = "ACP adapter for pi coding agent";
    homepage = "https://github.com/svkozak/pi-acp";
    license = licenses.mit;
    mainProgram = "pi-acp";
    platforms = platforms.all;
  };
}
