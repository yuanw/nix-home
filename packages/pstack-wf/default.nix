# Build pstack-wf offline against agent-cat's own GHC and Haskell package set.
# Reusing agentCat.nativeBuildInputs guarantees GHC and every transitive
# Haskell library match agent-cat without rebuilding or evaluating a second
# Haskell package set.
{
  pkgs,
  agentCatSrc,
  agentCat,
}:
pkgs.stdenv.mkDerivation {
  pname = "pstack-wf";
  version = "0.2.0.0";
  src = pkgs.lib.fileset.toSource {
    root = ./.;
    fileset = pkgs.lib.fileset.unions [
      ./pstack-wf.cabal
      ./bin
      ./src
    ];
  };

  nativeBuildInputs = agentCat.nativeBuildInputs;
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

    export CABAL_CONFIG="$TMPDIR/cabal-config"
    printf 'active-repositories: :none\n' > "$CABAL_CONFIG"

    cd "$TMPDIR/work"
    cabal --store-dir="$TMPDIR/cabal-store" --active-repositories=:none \
      build --offline --builddir="$TMPDIR/dist" -j"$NIX_BUILD_CORES" exe:pstack-wf
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    export CABAL_CONFIG="$TMPDIR/cabal-config"
    cd "$TMPDIR/work"
    install -D -m 0755 "$(cabal --store-dir="$TMPDIR/cabal-store" --active-repositories=:none \
      list-bin --offline --builddir="$TMPDIR/dist" exe:pstack-wf)" "$out/bin/pstack-wf"
    runHook postInstall
  '';

  meta.mainProgram = "pstack-wf";
}
