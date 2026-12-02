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
      :custom
      (ladybird-program "${ladybirdProgram}")
      :init
      ;; `ladybird-mode' manages its own command/insert states (`ladybird-command-mode');
      ;; keep Hel in emacs state so it does not intercept Ladybird's keys.
      (with-eval-after-load 'hel
        (hel-set-initial-state 'ladybird-mode 'emacs))
      ;; Open local HTML files (e.g. `W' / `browse-url-of-dired-file' in Dired)
      ;; in Ladybird while keeping http(s) URLs on `browse-url-browser-function'.
      (with-eval-after-load 'browse-url
        (add-to-list 'browse-url-handlers
                     '("\\`file://.*\\.html?\\'" . ladybird-browse-url))))
  '';
}
