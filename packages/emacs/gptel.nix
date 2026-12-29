{
  fetchFromGitHub,
  melpaBuild,
  writeText,
  lib,
  compat ? null,
  transient ? null,
  ...
}:

melpaBuild {
  pname = "gptel";
  version = "0.9.9.6-unstable-2026-12-22";

  src = fetchFromGitHub {
    owner = "karthink";
    repo = "gptel";
    rev = "8be3336b62cbe741de2125c76c757b17c641a3c7";
    #sha256 = lib.fakeSha256;
    sha256 = "sha256-AO/1UIJv3MrLfPGUg3B6SfiJ/rFmG78belntuY24RCk=";
  };

  packageRequires = [
    compat
    transient
  ];

  recipe = writeText "recipe" ''
    (gptel
     :repo "karthink/gptel"
     :fetcher github
     :files ("*.el"))
  '';

  meta = with lib; {
    description = "A simple LLM client for Emacs";
    homepage = "https://github.com/karthink/gptel";
    license = licenses.gpl3Only;
    maintainers = [ ];
    platforms = platforms.all;
  };
}
