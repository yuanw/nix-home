{
  pkgs,
  lspStyle,
  ...
}:

# Extensions for `nael-mode' on Eglot: VS Code-style Lean InfoView
# (`nael-extra-infoview'), inline `#eval' overlays, ElDoc message display,
# LSP-backed Lean 4 REPL (`nael-extra-repl'), scratch buffer, and
# `nael-extra-restart-file'.  Built from ../packages/nael-extra.
{
  enable = lspStyle == "eglot";

  overlay = final: _prev: {
    nael-extra = final.melpaBuild {
      pname = "nael-extra";
      version = "0.1.0";
      src = ../packages/nael-extra;
      files = ''("*.el")'';
      recipe = pkgs.writeText "recipe" ''
        (nael-extra
         :fetcher git
         :url "https://github.com/yuanw/nael-extra"
         :files ("*.el"))
      '';
      packageRequires = [
        final.nael
        final.eglot
      ];
      turnCompilationWarningToError = true;
    };
  };

  epkgs = epkgs: [ epkgs.nael-extra ];

  elisp = ''
    (use-package nael-extra
      :after nael
      :config
      (nael-extra-setup))
  '';

  requireEpkgs = false;
}
