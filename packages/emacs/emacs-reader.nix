{
  lib,
  stdenv,
  melpaBuild,
  fetchFromGitHub,
  mupdf-headless,
  pkg-config,
  ...
}:

let
  version = "0.4.1-unstable-2026-12-17";

  libName = "emureader-dyn${stdenv.hostPlatform.extensions.sharedLibrary}";

  src = fetchFromGitHub {
    owner = "emacsmirror";
    repo = "emureader";
    rev = "302b500a0b9e8cd8270b655e4713301f8d18236c";
    hash = "sha256-HWnfv15tJpfHIk8wUspD+RQj48NWbAgfMnbMpgbzP18=";
  };

  emureader-dyn = stdenv.mkDerivation {
    inherit version src;
    pname = "emureader-dyn";

    strictDeps = true;

    buildFlags = [
      "CC=cc"
      "USE_PKGCONFIG=yes"
    ];

    nativeBuildInputs = [ pkg-config ];

    buildInputs = [ mupdf-headless ];

    # Darwin: upstream disables pkg-config and expects Homebrew MuPDF; Nix has mupdf via pkg-config.
    # Also, HAVE_NIX=yes runs before the Darwin branch and forces USE_PKGCONFIG=no, which then
    # incorrectly selects the Homebrew MuPDF branch — skip that assignment on Darwin.
    # Still required as of 302b500 (2026-12-17): Makefile unchanged in this regard.
    postPatch = lib.optionalString stdenv.hostPlatform.isDarwin ''
      substituteInPlace Makefile \
        --replace-fail ''$'else ifeq ($(HAVE_NIX),yes)\n  $(info Nix detected: skipping pkg-config checks.)\n  USE_PKGCONFIG := no' \
        ''$'else ifeq ($(HAVE_NIX),yes)\n  ifneq ($(OS_NAME),Darwin)\n    $(info Nix detected: skipping pkg-config checks.)\n    USE_PKGCONFIG := no\n  endif'
      substituteInPlace Makefile \
        --replace-fail ''$'else ifeq ($(OS_NAME),Darwin)\n  $(info macOS detected: skipping pkg-config and using Homebrew for MuPDF paths.)\n  USE_PKGCONFIG := no' \
        ''$'else ifeq ($(OS_NAME),Darwin)\n  $(info macOS (Nix stdenv): use pkg-config for MuPDF)\n  USE_PKGCONFIG := yes'
    '';

    # Only build the shared library; skip autoloads generation and byte-compilation
    buildPhase = ''
      runHook preBuild
      make ${libName} $buildFlags
      runHook postBuild
    '';

    installPhase = ''
      runHook preInstall

      install -Dm444 -t $out/lib/ ${libName}

      runHook postInstall
    '';
  };

in
melpaBuild {
  pname = "emureader";

  inherit src version;

  files = ''
    (:defaults "${lib.getLib emureader-dyn}/lib/emureader-dyn.*")
  '';

  meta = {
    homepage = "https://github.com/emacsmirror/emureader";
    description = "General-purpose document reader for Emacs, backed by MuPDF";
    license = lib.licenses.gpl3Plus;
    maintainers = [ ];
  };
}
