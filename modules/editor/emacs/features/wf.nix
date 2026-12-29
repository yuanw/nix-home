{ nixConfig, ... }:

# The Emacs client of agent-workflows.
#
# `nixConfig` is the whole home-manager/darwin config handed in via
# nix-emacs-home's `_module.args`, so the load-path comes from
# modules.agent-cat.emacs.dir (the emacs/ directory of the agent-workflows
# input).
#
# The require is guarded on `noninteractive`: nix-emacs-home packs this Elisp
# into `default.el` and byte-compiles it during build, where the load-path
# names a store path that is only a runtime reference of the finished output
# rather than a build input.
#
# wf-manager-profiles is left alone: service mode reads client profile files
# written by `agentic-run --manager init`, which are state, not configuration.
let
  cfg = nixConfig.modules.agent-cat or { };
  emacsCfg = cfg.emacs or { };
  dir = emacsCfg.dir or null;
  enable = (cfg.enable or false) && (emacsCfg.enable or false) && dir != null;
in
{
  inherit enable;

  elisp =
    if enable then
      ''
        (add-to-list 'load-path "${dir}")
        (unless noninteractive
          (require 'wf-service))
      ''
    else
      "";
}
