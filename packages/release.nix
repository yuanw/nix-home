{
  pkgs ? import <nixpkgs> { },
  ...
}:
rec {
  alerter = pkgs.callPackage ./alerter { };
  autolith-acp = pkgs.callPackage ./autolith-acp.nix { };
  bandcamp-dl = pkgs.python3Packages.callPackage ./bandcamp { };
  cursor-agent-acp = pkgs.callPackage ./cursor-agent-acp.nix { };
  pi-acp = pkgs.callPackage ./pi-acp.nix { };
  auto-save = pkgs.callPackage ./emacs/auto-save.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub;
  };
  consult-omni = pkgs.callPackage ./emacs/consult-omni {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
  };
  emacs-reader = pkgs.callPackage ./emacs/emacs-reader.nix {
    inherit (pkgs)
      lib
      stdenv
      fetchFromGitHub
      mupdf-headless
      pkg-config
      ;
    melpaBuild = pkgs.emacs.pkgs.melpaBuild;
  };
  emacs-reveal = pkgs.callPackage ./emacs/emacs-reveal.nix {
    trivialBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitLab;
  };
  gptel = pkgs.callPackage ./emacs/gptel.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
  };
  gptel-agent = pkgs.callPackage ./emacs/gptel-agent.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
  };
  gptel-quick = pkgs.callPackage ./emacs/gptel-quick.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub;
  };
  hurl-mode = pkgs.callPackage ./emacs/hurl-mode.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
  };

  spookfox = pkgs.callPackage ./emacs/spookfox.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  knockknock = pkgs.callPackage ./emacs/knockknock.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub;
  };

  ob-gptel = pkgs.callPackage ./emacs/ob-gptel.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub;
  };

  ob-racket = pkgs.callPackage ./emacs/ob-racket.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  thrift-mode = pkgs.callPackage ./emacs/thrift-mode.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  ultra-scroll = pkgs.callPackage ./emacs/ultra-scroll.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
  };

  hel = pkgs.callPackage ./emacs/hel.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit ultra-scroll;
    inherit (pkgs.emacsPackages) avy dash pcre2el;
  };

  hel-leader = pkgs.callPackage ./emacs/hel-leader.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit hel;
    inherit (pkgs.emacsPackages) dash s;
  };

  hel-ghostel = pkgs.callPackage ./emacs/hel-ghostel.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit hel;
    inherit (pkgs.emacsPackages) dash ghostel;
  };

  hel-collection = pkgs.callPackage ./emacs/hel-collection.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit hel;
    inherit (pkgs.emacsPackages) dash;
  };

  hel-org = pkgs.callPackage ./emacs/hel-org.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit hel;
    inherit (pkgs.emacsPackages) dash org;
  };

  home-row-expreg = pkgs.callPackage ./emacs/expreg.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  acp = pkgs.callPackage ./emacs/acp.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  shell-maker = pkgs.callPackage ./emacs/shell-maker.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  md-ts-mode = pkgs.callPackage ./emacs/md-ts-mode.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  markdown-table-wrap = pkgs.callPackage ./emacs/markdown-table-wrap.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
  };

  pilish = pkgs.callPackage ./emacs/pilish.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit md-ts-mode markdown-table-wrap;
    transient = pkgs.emacs.pkgs.elpaPackages.transient;
    magit-section = pkgs.emacs.pkgs.melpaPackages.magit-section;
  };

  agent-shell = pkgs.callPackage ./emacs/agent-shell.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit shell-maker acp;
  };

  agent-shell-knockknock = pkgs.callPackage ./emacs/agent-shell-knockknock.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit agent-shell knockknock;
  };

  agent-shell-manager = pkgs.callPackage ./emacs/agent-shell-manager.nix {
    melpaBuild = pkgs.stdenv.mkDerivation;
    inherit (pkgs) fetchFromGitHub writeText;
    inherit agent-shell;
  };

  chroma-mcp = pkgs.python3Packages.callPackage ./chroma-mcp.nix { };
  tccutil = pkgs.python3Packages.callPackage ./tccutil { };
  pi-cursor-agent = pkgs.callPackage ./pi-extensions/pi-cursor-agent { };
  pi-interactive-shell = pkgs.callPackage ./pi-extensions/pi-interactive-shell.nix { };
  # Need mkPiExtension from the extensions set, so borrow the built attrs.
  pi-extensions-all = pkgs.callPackage ./pi-extensions { };
  pi-permission-gate = pi-extensions-all.pi-permission-gate;
  pi-slow-mode = pi-extensions-all.pi-slow-mode;
  pi-ponytail = pkgs.callPackage ./pi-extensions/pi-ponytail.nix { };
  pi-better = pkgs.callPackage ./pi-extensions/pi-better.nix { };
  pi-subagents = pkgs.callPackage ./pi-extensions/pi-subagents.nix { };
  pi-antigravity = pkgs.callPackage ./pi-extensions/pi-antigravity.nix { };
}
