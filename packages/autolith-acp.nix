{
  lib,
  stdenvNoCC,
  fetchFromGitHub,
}:
stdenvNoCC.mkDerivation {
  pname = "autolith-acp";
  version = "0.3.0";

  src = fetchFromGitHub {
    owner = "yuanw";
    repo = "autolith-acp";
    rev = "691f534e8622d32291f0a44353e19068cd42b942";
    hash = "sha256-R2MV4f7Vy7xSIIOOFRfK15lblHvPHF4/MTJcbMB+6XQ=";
  };

  dontBuild = true;

  installPhase = ''
    runHook preInstall

    dest="$out/share/autolith/lodes/autolith-acp"
    mkdir -p "$dest"
    cp -r autolith-acp.asd load.lisp src LICENSE README.md "$dest/"

    runHook postInstall
  '';

  meta = {
    description = "Agent Client Protocol (ACP) provider lode for Autolith with first-class agy support";
    homepage = "https://github.com/yuanw/autolith-acp";
    license = lib.licenses.isc;
    platforms = lib.platforms.all;
  };
}
