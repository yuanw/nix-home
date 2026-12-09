{
  pkgs,
  lspStyle,
  ...
}:

# Extensions for `nael-mode' on Eglot: VS Code-style Lean InfoView
# (`nael-extra-infoview'), inline `#eval' overlays, ElDoc message display,
# LSP-backed Lean 4 REPL (`nael-extra-repl'), scratch buffer, and
# `nael-extra-restart-file'.  Pinned to yuanw/nael-extra @ e6af7c4.
{
  enable = lspStyle == "eglot";

  overlay = final: _prev: {
    nael-extra = final.melpaBuild {
      pname = "nael-extra";
      version = "0.1.0";
      src = pkgs.fetchFromGitHub {
        owner = "yuanw";
        repo = "nael-extra";
        rev = "e6af7c49bff7545d4eed8e3b81a9cae606589ad7";
        hash = "sha256-+srSPnQVbmFSoCxgPIKhHHpMfBqYYS2ndmacWTKEnyA=";
      };
      # Same set as before; upstream also ships nael-extra-test.el, which is
      # part of the ERT suite and not needed in the package.
      files = ''("nael-extra.el" "nael-extra-eglot.el" "nael-extra-eval.el" "nael-extra-infoview.el" "nael-extra-repl.el")'';
      recipe = pkgs.writeText "recipe" ''
        (nael-extra
         :repo "yuanw/nael-extra"
         :fetcher github
         :files ("nael-extra.el" "nael-extra-eglot.el" "nael-extra-eval.el" "nael-extra-infoview.el" "nael-extra-repl.el"))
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
