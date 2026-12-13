{
  inputs,
  inputs',
  config,
  pkgs,
  ...
}:
{

  imports = [
    inputs.self.myModules.common
    inputs.self.myModules.darwin
    ../modules/hledger.nix
    # jellyfin-darwin.nix now lives in the nix-home-private repo (modules/jellyfin-darwin.nix)
  ];

  # 1Password comes from modules/_1password.nix now (pkgs._1password-gui into
  # /Applications, op into /usr/local/bin) - a cask copy here would register the
  # same bundle twice and fight the CLI integration.

  # No racket cask: nix-casks fetches it from mirror.racket-lang.org, which
  # rebuilt the 9.3 DMG in place, so the pinned hash can never match (still
  # broken upstream).  For Racket use pkgs.racket / modules.dev.racket instead.
  environment.casks = with inputs'.nix-casks.packages; [
    godot
    vlc
    brave-browser
  ];
  # determinate system
  nix.enable = false;

  # Phone/remote access: mist is already in the tailnet (tailscaled runs as a
  # LaunchDaemon and keeps its login, so no `tailscale up` after a reboot).  SSH
  # from the phone goes over the tailnet on port 22; see docs/tailscale-ssh.md.
  services.tailscale.enable = true;

  # Key-only SSH.  No ListenAddress: launchd owns the :22 socket (Sockets /
  # SocketServiceName in /System/Library/LaunchDaemons/ssh.plist) and hands it to
  # sshd, so binding to the tailnet address would not narrow the listener.  An
  # `AllowUsers yuan@100.64.0.0/10` (plus the tailnet v6 range) would restrict by
  # source address, but only blocks the LAN -- with the tunnel down the phone has
  # no route here anyway.  See docs/tailscale-ssh.md.
  services.openssh = {
    enable = true;
    extraConfig = ''
      PasswordAuthentication no
      MaxAuthTries 3
    '';
  };
  my = {
    username = "yuan";
    name = "Yuan Wang";
    hostname = "mist";
    workspaceDirectory = "workspaces";
    homeDirectory = "/Users/yuan";
    # This machine is the colmena control host, and asche's closure cannot even be
    # evaluated here without an x86_64-linux builder (ghc/IFD in its xmonad
    # config), so the daemon dispatches those to misfit.
    nix-builders = [
      "ssh-ng://yuan@misfit.lan x86_64-linux /etc/nix/misfit-builder-key 8 4 big-parallel"
    ];
  };

  # Pinning misfit's host key is what lets the daemon build there at all; without
  # it the ssh-ng session dies with "Host key verification failed", because the
  # daemon runs as root and root's known_hosts had never seen misfit.  This is the
  # trick nix-darwin's own linux-builder uses (modules/nix/linux-builder.nix:212):
  # /etc/ssh/ssh_config has `Include /etc/ssh/ssh_config.d/*`, so a drop-in here
  # is read by root's ssh too and nothing has to live under /var/root.
  #
  # IdentitiesOnly is deliberately not set: the daemon passes its own -i, and
  # forcing it here would break interactive `ssh misfit` from the agent.
  environment.etc."nix/misfit-builder-known_hosts".text = ''
    misfit.lan ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDx+Da0GK5PP3hskYnLn1zd/2iPnLMKl0S6Q2o+f/DEQ
  '';

  environment.etc."ssh/ssh_config.d/100-misfit-builder.conf".text = ''
    Host misfit.lan
      UserKnownHostsFile /etc/nix/misfit-builder-known_hosts
      StrictHostKeyChecking yes
  '';

  # `transcribe` (below) drives yt-dlp and ffmpeg off PATH, and it picks its
  # speech-to-text backend by looking names up on that PATH: $TRANSCRIBE_ASR_CMD
  # if something sets it (nothing here does now), then $WHISPER_MODEL with
  # whisper.cpp, then `cohere-transcribe'.  writeShellApplication keeps the
  # caller's PATH behind the script's own, so what this list buys is `which
  # ffmpeg' on a machine you ssh into, and a `transcribe` started from somewhere
  # that never went through a login shell.
  #
  # /opt/homebrew/bin used to be here for brew's whisper.cpp, and
  # pkgs.cohere-transcribe with python3Packages.huggingface-hub beside it for
  # Cohere Transcribe and the tool that fetched its weights.  All three are gone:
  # nixpkgs carries whisper.cpp (as `whisper-cpp', installing `whisper-cli'), and
  # on the one long lecture the Cohere model spent 58 minutes echoing sentences
  # it had already said, which is not a transcript.
  environment.systemPath = [
    "${pkgs.transcribe}/bin"
    "${pkgs.whisper-cpp}/bin"
  ];
  # The phone's own key (Termius).  Public, but it does unlock this box.
  # The silver-build-hub key is here too so silver's nix daemon can log in as
  # yuan and build aarch64-darwin closures (docs/harmonia-build-hub.org 3.1).
  # nix-darwin lands these in /etc/ssh/nix_authorized_keys.d/yuan, which sshd
  # reads through AuthorizedKeysCommand — *not* ~/.ssh/authorized_keys, which
  # nix-darwin never writes on macOS.  Check that file after darwin-rebuild.
  users.users.${config.my.username}.openssh.authorizedKeys.keys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHxznM8gR74HduksHumFTEBN0JjMmKdEIS+dpEyAFoZ5"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILeGertBlb+dywvvhHD4vpxH3D7B85q7jkzWSKatVIbJ silver-build-hub"
  ];

  home-manager.users.${config.my.username} =
    hm@{ lib, ... }:
    let
      emacsCfg = hm.config.emacs;
      neomacsPkg = inputs'.neomacs.packages.default;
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
      programs.git.settings.github.user = "yuanw";
      home.packages = [
        (pkgs.writeShellScriptBin "pi-review" (builtins.readFile ../scripts/pi-review))
        # Neomacs trial (side-by-side): wrapped with mist's nix-emacs-home
        # packages and generated default.el, exposing only neomacs/neomacsclient
        # to avoid colliding with GNU Emacs.
        (pkgs.runCommand "neomacs-side-by-side" { } ''
          mkdir -p "$out/bin"
          ln -s "${neomacsWrapped}/bin/neomacs" "$out/bin/neomacs"
          ln -s "${neomacsWrapped}/bin/neomacsclient" "$out/bin/neomacsclient"
        '')
      ];
    };

  # Speech to text: `transcribe <URL|file>` (packages/transcribe.nix).  A video
  # with captions goes through yt-dlp; everything else goes through the model,
  # which is handed the media file and prints text on stdout.  A file with no
  # speech in it has nothing to transcribe and is filed as a failed file, which
  # is what the quality gate in packages/transcribe.nix is for.
  #
  # Nothing here starts by itself: whisper.cpp is a command, not a service.
  #
  # The weights are not in Nix and are not gated either -- plain downloads from
  # HuggingFace, so no HF_TOKEN is wanted for them.
  #   curl -L -o ~/.local/share/whisper/models/ggml-small.en.bin \
  #     https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-small.en.bin
  # (base.en is 142 MB, small.en 466 MB; whisper.cpp reads it with -m, and a
  # .bin outside the Nix store is not GC'd, so name it here once it is down).
  modules = {
    betterdisplay = {
      enable = true;
      displays = {
        "BenQ RD280U" = {
          main = true;
          resolution = "1920x1280";
          hiDPI = true;
          rotation = 0;
          placement = "0x0";
        };
        "LG HDR 4K" = {
          resolution = "1080x1920";
          hiDPI = true;
          rotation = 90;
          # Corner-only staircase placement (bottom-left of 1920x1280 BenQ at 0x0)
          # per OmniWM's multi-monitor guide so inactive windows don't bleed across
          # a shared edge; logical left/right order lives in routingMonitors below.
          placement = "-1080x1280";
        };
      };
    };
    rex.enable = true;
    h.enable = true;
    _1password.enable = true;
    transcribe = {
      enable = true;
      # asrCmd stays "", which leaves whisper.cpp as the backend on this
      # machine: found on PATH, and given this model.
      whisperModel = "${config.my.homeDirectory}/.local/share/whisper/models/ggml-small.en.bin";
    };
    # common = {
    #   enable = true;
    #   supportLocalVirtualBuilder = true;
    # };
    mics-skills = {
      enable = true;
      skillDirs = [
        ".pi/agent/skills"
        ".gemini/config/skills"
      ];
    };
    pi = {
      enable = true;
      defaultProvider = "dgx-spark";
      defaultModel = "Inkling-2-Mini-Abliterated";
      extensions = {
        web-fetch.enable = true;
        antigravity.enable = true;
      };
      # Ships off (`on: false`); `/prompts ambition` turns it on for a session.
      promptSections = {
        ambition = ../modules/coding-agents/pi/prompts/ambition.md;
      };
    };
    secrets.agenix = {
      enable = true;
    };
    brew = {
      enable = true;
      masApps = {
        "Fresh Eyes" = 6480411697;
        "Keystroke Pro" = 1572206224;
      };
    };
    neru.enable = true;
    browsers = {
      librewolf = {
        enable = true;
        # Adds the Spookfox add-on; features/spookfox.nix follows this flag.
        spookfox.enable = true;
      };
      ladybird.enable = true;
      defaultBrowser = "librewolf";
    };
    editors.emacs = {
      enable = true;
      enableLatex = false;
      enableService = true;

    };
    dev = {
      scheme.enable = true;
      python.enable = true;
    };

    antigravity-cli = {
      enable = true;
    };
    meridian = {
      enable = true;
    };
    hermes-agent = {
      enable = false;
      enableGateway = false;
      enableDashboard = false;
      environment = {
        DEEPSEEK_BASE_URL = "http://dgx-spark.local:8000/v1";
        DEEPSEEK_API_KEY = "not-needed";
      };
      config = {
        model = "deepseek-v4-flash";
        custom_providers = [
          {
            name = "dgx-spark";
            base_url = "http://dgx-spark.local:8000/v1";
          }
        ];
      };
    };
    terminal = {
      enable = true;
    };
    vicinae = {
      enable = true;
      passExtension.enable = true;
      settings.global_shortcuts.toggle = "cmd+space";
    };
    wm = {
      # OmniWM trial. Revert with yabai.enable = true and
      # yabai.enableJankyborders = true (the two cannot both be on).
      omniwm = {
        enable = true;
        # Two-monitor Mac mini desk topology (LG left, BenQ right); UUIDs are
        # resolved automatically by omniwm-sync-displays.
        routingMonitors = [
          {
            name = "LG HDR 4K";
            gridColumn = 0;
            gridRow = 0;
          }
          {
            name = "BenQ RD280U";
            gridColumn = 1;
            gridRow = 0;
          }
        ];
        workspaceMonitors = [
          {
            type = "specificDisplay";
            name = "BenQ RD280U";
          } # 1
          {
            type = "specificDisplay";
            name = "BenQ RD280U";
          } # 2
          {
            type = "specificDisplay";
            name = "BenQ RD280U";
          } # 3
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 4
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 5
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 6
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 7
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 8
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 9
        ];
        extraAppRules = [
          {
            id = "9E5F0D5B-B984-4863-ADBD-131BCEE99FE3";
            bundleId = "org.nixos.librewolf";
            assignToWorkspace = "6";
            layout = "tile";
          }
          {
            id = "A4D7196F-00E7-422C-85DF-0EB4D458051F";
            bundleId = "org.gnu.Emacs";
            assignToWorkspace = "2";
            layout = "tile";
          }
        ];
      };
    };
  };
}
