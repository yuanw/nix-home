# Build pstack-wf offline against agent-cat's own GHC and Haskell package set.
# Reusing agenticRun.nativeBuildInputs guarantees GHC and every transitive
# Haskell library match agent-cat without rebuilding or evaluating a second
# Haskell package set.
{
  pkgs,
  agentCatSrc,
  agenticRun,
}:
pkgs.stdenv.mkDerivation {
  pname = "pstack-wf";
  version = "0.1.0.0";
  src = pkgs.lib.fileset.toSource {
    root = ./.;
    fileset = pkgs.lib.fileset.unions [
      ./pstack-wf.cabal
      ./bin
      ./src
    ];
  };

  nativeBuildInputs = agenticRun.nativeBuildInputs;
  LANG = "C.UTF-8";
  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME" "$TMPDIR/work/pstack-wf" "$TMPDIR/work/agent-cat"
    cp -r ./* "$TMPDIR/work/pstack-wf/"
    cp -r ${agentCatSrc}/* "$TMPDIR/work/agent-cat/"
    chmod -R u+w "$TMPDIR/work"

    cat > "$TMPDIR/work/cabal.project" <<'EOF'
    packages:
      ./pstack-wf
      ./agent-cat
    EOF

    cd "$TMPDIR/work"
    cabalOffline() {
      cabal --store-dir="$TMPDIR/cabal-store" --active-repositories=:none \
        "$1" --offline --builddir="$TMPDIR/dist" \
        --datadir="$out/share/agentic" --datasubdir=. \
        --with-compiler="$(command -v ghc)" --with-hc-pkg="$(command -v ghc-pkg)" \
        --enable-optimization=1 "''${@:2}"
    }
    cabalOffline build -j"$NIX_BUILD_CORES" --ghc-options=-j exe:pstack-wf
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    cd "$TMPDIR/work"
    cabalOffline() {
      cabal --store-dir="$TMPDIR/cabal-store" --active-repositories=:none \
        "$1" --offline --builddir="$TMPDIR/dist" \
        --datadir="$out/share/agentic" --datasubdir=. \
        --with-compiler="$(command -v ghc)" --with-hc-pkg="$(command -v ghc-pkg)" \
        --enable-optimization=1 "''${@:2}"
    }
    install -D -m 0755 "$(cabalOffline list-bin exe:pstack-wf)" "$out/bin/pstack-wf"
    for file in engine/acp/test/stub_adapter.py doc/examples/manager-serve.json doc/examples/manager-offline.json; do
      install -D -m 0644 "agent-cat/$file" "$out/share/agentic/$file"
    done
    runHook postInstall
  '';

  meta.mainProgram = "pstack-wf";
}
