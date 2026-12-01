{
  pkgs,
  lib,
  ...
}:

let
  ladybirdProgram = lib.getExe pkgs.ladybird-emacs;
in
{
  epkgs = epkgs: [
    epkgs.ladybird
  ];

  elisp = ''
    (use-package ladybird
      :commands (ladybird
                 ladybird-browse-url
                 ladybird-connect
                 ladybird-attach
                 ladybird-start-server)
      :preface
      (defun my/ladybird-disable-hel ()
        "Disable `hel-local-mode' in Ladybird buffers."
        (when (bound-and-true-p hel-local-mode)
          (hel-local-mode -1)))
      :custom
      (ladybird-program "${ladybirdProgram}")
      :hook
      (ladybird-mode . my/ladybird-disable-hel))
  '';
}
