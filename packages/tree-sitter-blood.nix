{
  lib,
  stdenv,
  fetchFromGitHub,
}:

let
  soExt = if stdenv.hostPlatform.isDarwin then "dylib" else "so";
in
# Tree-sitter grammar for Blood (ABI 15, synced from anomalyco/blood/editors/tree-sitter).
# Outputs $out/lib/libtree-sitter-blood.{dylib,so} for Emacs `treesit-extra-load-path`.
stdenv.mkDerivation {
  pname = "tree-sitter-blood";
  version = "0.1.0-unstable-2026-12-22";

  src = fetchFromGitHub {
    owner = "anomalyco";
    repo = "tree-sitter-blood";
    rev = "53868306130cb4039580b2d12bf9d57684f93ab8";
    hash = "sha256-5QUow1++wPsIuoDDuCIO/WQfLENPzgGqlgAFRE8BxIc=";
  };

  buildPhase = ''
    runHook preBuild
    $CC -shared -fPIC -O2 -Isrc src/parser.c src/scanner.c \
      ${lib.optionalString stdenv.hostPlatform.isDarwin "-Wl,-install_name,$out/lib/libtree-sitter-blood.dylib"} \
      -o libtree-sitter-blood.${soExt}
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -Dm755 libtree-sitter-blood.${soExt} "$out/lib/libtree-sitter-blood.${soExt}"
    if [ -d queries ]; then
      mkdir -p "$out/queries"
      cp -R queries/. "$out/queries/"
    fi
    runHook postInstall
  '';

  meta = {
    description = "Tree-sitter grammar for the Blood programming language";
    homepage = "https://github.com/anomalyco/tree-sitter-blood";
    license = lib.licenses.mit;
    platforms = lib.platforms.all;
  };
}
