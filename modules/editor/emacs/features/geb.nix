{
  nixConfig,
  lib,
  ...
}:
let
  enableGeb = lib.attrByPath [ "modules" "geb" "enable" ] false nixConfig;
  gebPkg = lib.attrByPath [ "modules" "geb" "package" ] null nixConfig;
in
{
  elisp = lib.optionalString (enableGeb && gebPkg != null) ''
    (use-package geb-org
      :load-path "${gebPkg}/share/emacs/site-lisp"
      :commands (geb-org-session
                 geb-org-prompt
                 geb-org-continue
                 geb-org-insert-transaction
                 geb-org-approve-at-point
                 geb-org-reject-at-point
                 geb-org-knowledge)
      :config
      (setq geb-org-runtime-bin "${gebPkg}/bin/geb-runtime"
            geb-org-kernel-bin "${gebPkg}/bin/geb-kernel"))
  '';
}
