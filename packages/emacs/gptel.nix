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
  version = "0.9.9.6-unstable-2026-12-16";

  src = fetchFromGitHub {
    owner = "karthink";
    repo = "gptel";
    rev = "ebb1fa72149996d260e94b521489c3f3bd9d1390";
    #sha256 = lib.fakeSha256;
    sha256 = "sha256-yQM1y1MWr75zPiQtNm6lgQ84m0MDQ8ZnYUnjpzulZGY=";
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
