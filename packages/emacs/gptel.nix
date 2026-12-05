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
  version = "0.9.9.6-unstable-2026-11-30";

  src = fetchFromGitHub {
    owner = "karthink";
    repo = "gptel";
    rev = "9fdb9024906797dc650abe00d13305a2bf9bd88d";
    #sha256 = lib.fakeSha256;
    sha256 = "sha256-OkVUTiESksuDeZx3XJGtx46oAbBQrnHaGWxCKaUKizQ=";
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
