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
      :preface
      ;; `project-projectile' runs ahead of `project-try-vc', so in repos whose
      ;; Lake project lives in a subdirectory (e.g. `lean/lakefile.lean'), Eglot
      ;; would start `lake serve' at the git root instead of the Lake root.
      (defun my/nael-project-find-lake (dir)
        "Locate the nearest Lake project root for DIR."
        (when-let* ((root (locate-dominating-file
                           dir
                           (lambda (d)
                             (or (file-exists-p (expand-file-name "lakefile.lean" d))
                                 (file-exists-p (expand-file-name "lakefile.toml" d)))))))
          (or (project-try-vc root)
              (cons 'transient (expand-file-name root)))))

      (defun my/nael-enable-lake-project-root ()
        "Prefer the nearest Lake project root over Projectile in `nael-mode'."
        (add-hook 'project-find-functions #'my/nael-project-find-lake -10 t))
      :config
      (add-hook 'nael-mode-hook #'my/nael-enable-lake-project-root -10)
      (nael-extra-setup))
  '';

  requireEpkgs = false;
}
