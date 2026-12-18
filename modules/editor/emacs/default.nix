# most of this is stealed from rycee emacs module
# https://git.sr.ht/~rycee/configurations/tree/master/item/user/emacs.nix
# other codes stealed from
# https://github.com/hlissner/dotfiles/blob/master/modules/editors/emacs.nix
# and adamcstephens emacs module
# https://github.com/adamcstephens/dotfiles/blob/34f28fc71cad6ffbf463eee00730f75ee39c1b4c/apps/emacs/default.nix
{
  config,
  lib,
  pkgs,
  isDarwin,
  ...
}:
let
  cfg = config.modules.editors.emacs;
  aspell = (
    pkgs.aspellWithDicts (ds: [
      ds.en
    ])
  );
in
with lib;
{
  options.modules.editors.emacs = {
    enable = mkOption {
      type = types.bool;
      default = false;
    };

    pkg = mkOption {
      type = types.package;
      default = pkgs.emacs-git;
    };

    lspStyle = mkOption {
      type = types.enum [
        "eglot"
        "lsp-bridge"
        "lspce"
        "lsp-mode"
      ];
      default = "eglot";
    };
    enableLatex = mkOption {
      type = types.bool;
      default = true;
    };

    enableService = mkOption {
      type = types.bool;
      default = false;
    };

    modalEditing = mkOption {
      type = types.enum [
        "none"
        "hel"
      ];
      default = "hel";
      description = ''
        Modal editing layer for Emacs.
        - "none": no modal editing
        - "hel": Helix emulation layer

        A further layer (say meow) needs a feature file in ./features before it
        can be listed here.
      '';
    };

    ladybird = {
      extensions = {
        packages = mkOption {
          type = types.listOf types.package;
          default = with pkgs.nur.repos.rycee.firefox-addons; [
            ublock-origin
          ];
          description = ''
            WebExtension packages to load into `ladybird-emacs` (mirrors Home
            Manager's `programs.firefox.profiles.<name>.extensions.packages`).
            Accepts NUR `firefox-addons` derivations (with `addonId` and a packed
            `.xpi`) or unpacked WebExtension directories.
          '';
        };

        directory = mkOption {
          type = types.str;
          default = ".local/share/ladybird/nix-extensions";
          description = ''
            Directory relative to `$HOME` where Nix-managed extensions are copied
            as regular files (not `/nix/store` symlinks) so Ladybird's canonical
            path UUID binding survives Nix updates.
          '';
        };

        loadPaths = mkOption {
          type = types.listOf types.str;
          internal = true;
          readOnly = true;
          default = map (
            ext:
            let
              name = if ext ? addonId then "${ext.addonId}.xpi" else ext.pname or ext.name;
            in
            "${config.my.homeDirectory}/${cfg.ladybird.extensions.directory}/${name}"
          ) cfg.ladybird.extensions.packages;
        };
      };
    };
  };

  config = mkIf cfg.enable (mkMerge [
    (mkIf cfg.enableLatex {
      home-manager.users.${config.my.username} =
        { pkgs, ... }:
        {
          home.packages = with pkgs; [
            stable.texlive.combined.scheme-medium
          ];
        };
    })

    # Everything below is the same whichever way Emacs is configured: the tools
    # Emacs shells out to, the yasnippet snippets, the grammar checker config.
    {
      fonts.packages = [ pkgs.emacs-all-the-icons-fonts ];

      home-manager.users.${config.my.username} =
        hm@{ ... }:
        {
          home = {
            # https://www.reddit.com/r/NixOS/comments/vh2kf7/home_manager_mkoutofstoresymlink_issues/
            # config.lib.file.mkOutOfStoreSymlink is provided by the home-manager module,
            # but it appears { config, pkgs, ...}: at the top of users/nic/default.nix is not running in
            # the context of home-manager
            file.".emacs.d/snippets".source =
              hm.config.lib.file.mkOutOfStoreSymlink "${config.my.nixHomeDirectory}/modules/editor/emacs/snippets";

            packages = with pkgs; [
              # git
              (ripgrep.override { withPCRE2 = true; })
              gnutls # for TLS connectivity
              cmake
              #enchant
              ## Optional dependencies
              fd # faster file finding for project.el
              imagemagick # for image-dired
              zstd
              html-tidy
              shfmt
              ## Module dependencies
              # :checkers spell
              aspell
              # :checkers grammar
              languagetool
              # :tools editorconfig
              editorconfig-core-c # per-project style config
              # :tools lookup & :lang org +roam
              sqlite
              # wordnet
              # :lang latex & :lang org (latex previews)
              #: js
              # nodePackages.eslint
              #: markdown

              #: sh
              bash-language-server
              #: toml
              taplo
              #: web-mode
              js-beautify
              stylelint
              # :lang yaml
              yaml-language-server
              # hurl-mode / org-babel-hurl
              stable.hurl
              tree-sitter
              # emacsWithDeps
              (vale.withStyles (s: [
                s.alex
                s.google
                s.microsoft
                s.joblint
                s.proselint
                s.write-good
              ]))
              # Keep `ladybird-emacs` in the closure (and on PATH as `ladybird-emacs`)
              # without exposing its `Applications/Ladybird.app` alongside `ladybird-bin`.
              (pkgs.runCommand "ladybird-emacs-bin" { } ''
                mkdir -p "$out/bin"
                ln -s ${lib.getExe pkgs.ladybird-emacs} "$out/bin/ladybird-emacs"
              '')
            ];
            file.".vale.ini".text = ''
              [*]
              BasedOnStyles = alex, Google, Microsoft, Joblint, proselint, write-good
            '';

            # Materialize Nix-managed WebExtensions as real files (not /nix/store
            # symlinks): Ladybird binds each extension ID to its canonical path in
            # ExtensionUUIDs.json, so a changing store path would trigger
            # IdOfAnotherDirectory on every Nix update.
            activation.ladybirdEmacsExtensions =
              let
                extDir = "${config.my.homeDirectory}/${cfg.ladybird.extensions.directory}";
                firefoxAppId = "{ec8030f7-c20a-464f-9b0e-13a3a9e97384}";
                resolved = map (
                  ext:
                  if ext ? addonId then
                    {
                      name = "${ext.addonId}.xpi";
                      src = "${ext}/share/mozilla/extensions/${firefoxAppId}/${ext.addonId}.xpi";
                      isDir = false;
                    }
                  else
                    {
                      name = ext.pname or ext.name;
                      src = "${ext}";
                      isDir = true;
                    }
                ) cfg.ladybird.extensions.packages;
                keepCase = lib.concatMapStringsSep "|" (e: lib.escapeShellArg e.name) resolved;
                syncCommands = lib.concatMapStringsSep "\n" (
                  e:
                  if e.isDir then
                    ''
                      rm -rf "$ext_dir"/${lib.escapeShellArg e.name}
                      cp -rL ${lib.escapeShellArg e.src} "$ext_dir"/${lib.escapeShellArg e.name}
                      chmod -R u+w "$ext_dir"/${lib.escapeShellArg e.name}
                    ''
                  else
                    ''
                      if ! cmp -s ${lib.escapeShellArg e.src} "$ext_dir"/${lib.escapeShellArg e.name}; then
                        install -m 0644 ${lib.escapeShellArg e.src} "$ext_dir"/${lib.escapeShellArg e.name}
                      fi
                    ''
                ) resolved;
              in
              hm.lib.hm.dag.entryAfter [ "writeBoundary" ] ''
                ext_dir=${lib.escapeShellArg extDir}
                mkdir -p "$ext_dir"
                ${syncCommands}
                for entry in "$ext_dir"/*; do
                  [ -e "$entry" ] || continue
                  base="$(basename "$entry")"
                  case "$base" in
                    ${if resolved == [ ] then "" else "${keepCase}) continue ;;\n"}
                    *) rm -rf "$entry" ;;
                  esac
                done
              '';
          };

          programs.zsh.sessionVariables = {
            ASPELL_CONF = "dict-dir ${aspell}/lib/aspell";
          }
          // lib.optionalAttrs isDarwin {
            # nix-shell/direnv rewrite $TMPDIR, so emacsclient looked in the wrong
            # place from tmux panes and dev shells. Pin the real socket path.
            EMACS_SOCKET_NAME = "/tmp/run-${config.my.username}/emacs/server";
            # Match the Emacs launchd agent's XDG_RUNTIME_DIR so socket-based
            # tools (e.g. ladybird.el) share a short, stable socket directory.
            XDG_RUNTIME_DIR = "/tmp/run-${config.my.username}";
          };
        };
    }
  ]);
}
