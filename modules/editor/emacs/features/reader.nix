{
  epkgs = epkgs: [ epkgs.emureader ];

  elisp = ''
    (use-package emureader
      :defer t
      :mode (("\\.pdf\\'" . emureader-mode))
      :config
      ;; emureader re-registers every format it supports, epub included, when it
      ;; loads.  Keep epub on nov, which shows metadata and covers properly.
      (add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode)))
  '';
}
