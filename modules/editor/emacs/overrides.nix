{
  pkgs,
  lib,
  packagePath,
}:

self: _super:
{

  # Patches this config keeps out of nixpkgs' Emacs.  They have to go on the
  # `emacs' inside the package scope, because that is the Emacs `withPackages'
  # wraps; overriding `cfg.pkg' with `overrideAttrs' keeps the stale `passthru'
  # package set and silently patches nothing.
  emacs = _super.emacs.overrideAttrs (prev: {
    patches =
      (lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
        ./patches/system-appearance.patch
        ./patches/fix-ns-x-colors.patch
        ./patches/round-undecorated-frame.patch
      ])
      ++ (prev.patches or [ ]);
  });

  gptel = (
    pkgs.callPackage "${packagePath}/gptel.nix" {
      inherit (pkgs)
        fetchFromGitHub
        writeText
        unstableGitUpdater
        ;
      inherit lib;
      inherit (self)
        melpaBuild
        transient
        compat
        ;
    }
  );
  acp = (
    pkgs.callPackage "${packagePath}/acp.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  shell-maker = (
    pkgs.callPackage "${packagePath}/shell-maker.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  md-ts-mode = (
    pkgs.callPackage "${packagePath}/md-ts-mode.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  markdown-table-wrap = (
    pkgs.callPackage "${packagePath}/markdown-table-wrap.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  pilish = (
    pkgs.callPackage "${packagePath}/pilish.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        transient
        magit-section
        md-ts-mode
        markdown-table-wrap
        ;
    }
  );
  agent-shell = (
    pkgs.callPackage "${packagePath}/agent-shell.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild shell-maker acp;
    }
  );
  agent-shell-knockknock = (
    pkgs.callPackage "${packagePath}/agent-shell-knockknock.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild agent-shell knockknock;
    }
  );
  agent-shell-manager = (
    pkgs.callPackage "${packagePath}/agent-shell-manager.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild agent-shell;
    }
  );
  # The LispM Agent stack (lispm-ui, lispm-kernel, lispm-auth -> lispm-agent).
  lispm-ui = (
    pkgs.callPackage "${packagePath}/lispm-ui.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  lispm-kernel = (
    pkgs.callPackage "${packagePath}/lispm-kernel.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  lispm-auth = (
    pkgs.callPackage "${packagePath}/lispm-auth.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  lispm-agent = (
    pkgs.callPackage "${packagePath}/lispm-agent.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        mcp
        eat
        lispm-ui
        lispm-auth
        lispm-kernel
        ;
    }
  );
  whisper = (
    pkgs.callPackage "${packagePath}/whisper-el.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  # The ETAF stack (ecss -> ebox -> etaf -> etaf-ui -> etaf-pi).  None of them
  # are in nixpkgs' Emacs package set, so the whole chain is kept here.
  ecss = (
    pkgs.callPackage "${packagePath}/ecss.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  ebox = (
    pkgs.callPackage "${packagePath}/ebox.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit lib;
      inherit (self) melpaBuild ecss;
    }
  );
  etaf = (
    pkgs.callPackage "${packagePath}/etaf.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit lib;
      inherit (self) melpaBuild ebox ecss;
    }
  );
  etaf-ui = (
    pkgs.callPackage "${packagePath}/etaf-ui.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit lib;
      inherit (self) melpaBuild ebox etaf;
    }
  );
  etaf-pi = (
    pkgs.callPackage "${packagePath}/etaf-pi.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit lib;
      inherit (self) melpaBuild etaf etaf-ui;
    }
  );
  moonbit-mode = (
    pkgs.callPackage "${packagePath}/moonbit-mode.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit (self) trivialBuild;
    }
  );
  hel = (
    pkgs.callPackage "${packagePath}/hel.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        pcre2el
        dash
        avy
        ultra-scroll
        ;
    }
  );
  hel-leader = (
    pkgs.callPackage "${packagePath}/hel-leader.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        hel
        dash
        s
        ;
    }
  );
  hel-ghostel = (
    pkgs.callPackage "${packagePath}/hel-ghostel.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        hel
        ghostel
        dash
        ;
    }
  );
  hel-collection = (
    pkgs.callPackage "${packagePath}/hel-collection.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        hel
        dash
        ;
    }
  );
  hel-org = (
    pkgs.callPackage "${packagePath}/hel-org.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self)
        melpaBuild
        hel
        dash
        org
        ;
    }
  );
  ultra-scroll = (
    pkgs.callPackage "${packagePath}/ultra-scroll.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit lib;
      inherit (self) melpaBuild;
    }
  );
  ask-mode = (
    pkgs.callPackage "${packagePath}/ask-mode" {
      inherit (pkgs) haskellPackages;
      inherit (self) melpaBuild;
    }
  );
  auto-save = (
    pkgs.callPackage "${packagePath}/auto-save.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit (self) melpaBuild;
    }
  );
  gptel-quick = (
    pkgs.callPackage "${packagePath}/gptel-quick.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit (self)
        melpaBuild
        compat
        gptel
        ;
    }
  );
  knockknock = (
    pkgs.callPackage "${packagePath}/knockknock.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit (self)
        melpaBuild
        posframe
        nerd-icons
        ;
    }
  );
  consult-omni = (
    pkgs.callPackage "${packagePath}/consult-omni" {
      inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
      inherit lib;
      inherit (self)
        browser-hist
        consult
        consult-notes
        elfeed
        embark
        melpaBuild
        yequake
        ;
    }
  );
  hurl-mode = (
    pkgs.callPackage "${packagePath}/hurl-mode.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit (self) melpaBuild;
    }
  );
  spookfox = (
    pkgs.callPackage "${packagePath}/spookfox.nix" {
      inherit (pkgs) fetchFromGitHub writeText;
      inherit (self) melpaBuild websocket;
    }
  );
  emureader = (
    pkgs.callPackage "${packagePath}/emacs-reader.nix" {
      inherit (pkgs)
        lib
        stdenv
        fetchFromGitHub
        mupdf-headless
        pkg-config
        ;
      inherit (self) melpaBuild;
    }
  );
  ladybird = (
    pkgs.callPackage "${packagePath}/ladybird.nix" {
      inherit (pkgs)
        lib
        stdenv
        fetchFromGitHub
        writeText
        zig_0_17
        runCommand
        runtimeShell
        ;
      apple-sdk = if pkgs.stdenv.hostPlatform.isDarwin then pkgs.apple-sdk else null;
      inherit (self) melpaBuild;
    }
  );
  ob-racket = (
    pkgs.callPackage "${packagePath}/ob-racket.nix" {
      inherit (pkgs) fetchFromGitHub writeText unstableGitUpdater;
      inherit (self) melpaBuild;
    }
  );
  ob-lean4 = (
    pkgs.callPackage "${packagePath}/ob-lean4.nix" {
      inherit (pkgs) fetchFromGitHub;
      inherit (self) trivialBuild;
    }
  );
  prot-common = self.trivialBuild {
    pname = "prot-common";
    version = "0.0.1";
    src = ./packages/prot-common.el;
  };
  prot-modeline = self.trivialBuild {
    pname = "prot-modeline";
    version = "0.0.1";
    src = ./packages/prot-modeline.el;
    packageRequires = [ self.prot-common ];
  };
  blood-ts-mode = self.trivialBuild {
    pname = "blood-ts-mode";
    version = "0.1.0";
    src = ./packages/blood-ts-mode.el;
  };
}
// (
  (import ./ghostel.nix {
    inherit pkgs lib;
    isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  }).emacsOverrides
    self
    _super
)
