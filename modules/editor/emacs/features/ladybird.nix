{
  pkgs,
  lib,
  nixConfig,
  ...
}:

let
  ladybirdProgram = lib.getExe pkgs.zweipunkt;
  extensionPaths = nixConfig.modules.editors.emacs.ladybird.extensions.loadPaths;
  extensionArgs = lib.concatMap (path: [
    "--load-extension"
    path
  ]) extensionPaths;
  escapeElisp = lib.replaceStrings [ "\\" "\"" ] [ "\\\\" "\\\"" ];
  customForms = lib.concatStringsSep "\n  " (
    [
      ''(ladybird-program "${ladybirdProgram}")''
      "(ladybird-module-auto-install nil)"
    ]
    ++
      lib.optional (extensionArgs != [ ])
        "(ladybird-program-arguments '(${
          lib.concatMapStringsSep " " (arg: ''"${escapeElisp arg}"'') extensionArgs
        }))"
  );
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
                 ladybird-start-server
                 ladybird-stop-server
                 ladybird-downloads
                 ladybird-bookmark-jump)
      :custom
      ${customForms}
      :init
      ;; `ladybird-mode' manages its own command/insert states (`ladybird-command-mode');
      ;; keep Hel in emacs state so it does not intercept Ladybird's keys.
      (with-eval-after-load 'hel
        (hel-set-initial-state 'ladybird-mode 'emacs))
      ;; Open local HTML files (e.g. `W' / `browse-url-of-dired-file' in Dired)
      ;; in Ladybird while keeping http(s) URLs on `browse-url-browser-function'.
      (with-eval-after-load 'browse-url
        (add-to-list 'browse-url-handlers
                     '("\\`file://.*\\.html?\\'" . ladybird-browse-url)))
      :config
      (with-eval-after-load 'org
        (require 'ladybird-org)))
  '';
}
