{
  lib,
  nodejs,
  buildNpmPackage,
  fetchFromGitHub,
}:
buildNpmPackage rec {
  pname = "pi-acp";
  version = "0.0.36-unstable-2026-12-30";

  src = fetchFromGitHub {
    owner = "svkozak";
    repo = "pi-acp";
    rev = "f143f4c9a85574fea35c98fa261080e7e9d6c823";
    hash = "sha256-rZ7+CbnbRbA4TJ/IzVXAnDxIlJ4AQ6W+TI0qKWQxB2Y=";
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
