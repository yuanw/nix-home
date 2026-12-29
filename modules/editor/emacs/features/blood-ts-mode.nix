{
  epkgs = epkgs: [
    epkgs.blood-ts-mode
  ];

  elisp = ''
    (use-package blood-ts-mode
      :mode "\\.blood\\'")
  '';
}
