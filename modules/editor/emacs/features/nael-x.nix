{
  pkgs,
  lspStyle,
  ...
}:

# Extensions for `nael-mode' on Eglot: inline `#eval' overlays, ElDoc message
# display, LSP-backed Lean 4 REPL (`nael-x-repl'), scratch buffer, and
# `nael-x-restart-file'.  Built from the local package in ../packages/nael-x.
{
  enable = lspStyle == "eglot";

  overlay = final: _prev: {
    nael-x = final.melpaBuild {
      pname = "nael-x";
      version = "0.1.0";
      src = ../packages/nael-x;
      files = ''("*.el")'';
      recipe = pkgs.writeText "recipe" ''
        (nael-x
         :fetcher git
         :url "https://github.com/yuanw/nael-x"
         :files ("*.el"))
      '';
      packageRequires = [
        final.nael
        final.eglot
      ];
      turnCompilationWarningToError = true;
    };
  };

  epkgs = epkgs: [ epkgs.nael-x ];

  elisp = ''
    (use-package nael-x
      :after nael
      :config
      (nael-x-setup))
  '';

  requireEpkgs = false;
}
