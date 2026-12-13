# Neomacs (GPU-accelerated Emacs in Rust) side-by-side with GNU Emacs,
# reusing the host's nix-emacs-home package set and generated default.el.
{
  config,
  lib,
  pkgs,
  inputs',
  ...
}:
let
  cfg = config.modules.editors.neomacs;
in
{
  options.modules.editors.neomacs = {
    enable = lib.mkEnableOption "Neomacs side-by-side with GNU Emacs";

    package = lib.mkOption {
      type = lib.types.package;
      default = inputs'.neomacs.packages.default;
      defaultText = lib.literalExpression "inputs'.neomacs.packages.default";
      description = "The Neomacs package to wrap with the nix-emacs-home configuration.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = config.modules.editors.emacs.enable;
        message = "modules.editors.neomacs requires modules.editors.emacs.enable = true because it shares the nix-emacs-home configuration and emacs-module.h header.";
      }
    ];

    home-manager.users.${config.my.username} =
      hm@{ ... }:
      let
        emacsCfg = hm.config.emacs;
        neomacsPkg = cfg.package;
        # Upstream Neomacs doesn't install include/emacs-module.h yet, which
        # dynamic modules (jinx, ghostel) expect under ${emacs}/include.
        neomacsWithHeaders =
          (pkgs.symlinkJoin {
            name = "neomacs-${neomacsPkg.version}";
            paths = [
              neomacsPkg
              (pkgs.runCommand "neomacs-emacs-module-h" { } ''
                mkdir -p "$out/include"
                ln -s "${emacsCfg.finalPackage.emacs}/include/emacs-module.h" "$out/include/emacs-module.h"
              '')
            ];
            inherit (neomacsPkg) meta passthru;
          }).overrideAttrs
            {
              inherit (neomacsPkg) version setupHook src;
            };
        enabledFeatures = lib.sortOn (f: [
          f.order
          f.name
        ]) (lib.filter (f: f.enable) (lib.attrValues emacsCfg.features));
        epkgsOf = scope: lib.concatMap (f: f.epkgs scope) enabledFeatures;
        neomacsScope = (pkgs.emacsPackagesFor neomacsWithHeaders).overrideScope (
          lib.composeManyExtensions (
            [
              emacsCfg.overlay
              # overrides.nix patches GNU Emacs C sources; restore Neomacs here.
              (_final: _prev: { emacs = neomacsWithHeaders; })
            ]
            ++ map (f: f.overlay) enabledFeatures
            ++ [
              (final: _prev: {
                default = final.trivialBuild {
                  pname = "default";
                  version = "0.1.0";
                  src = emacsCfg.initFile;
                  packageRequires = epkgsOf final;
                };
              })
            ]
          )
        );
        neomacsWrapped = neomacsScope.withPackages (
          epkgs: (epkgsOf epkgs) ++ lib.optional (emacsCfg.initContent != "") epkgs.default
        );
      in
      {
        home.packages = [
          # Expose only neomacs/neomacsclient to avoid colliding with GNU Emacs.
          (pkgs.runCommand "neomacs-side-by-side" { } ''
            mkdir -p "$out/bin"
            ln -s "${neomacsWrapped}/bin/neomacs" "$out/bin/neomacs"
            ln -s "${neomacsWrapped}/bin/neomacsclient" "$out/bin/neomacsclient"
          '')
        ];
      };
  };
}
