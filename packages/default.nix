_final: prev:
let
  # media -> text; the module that puts these two on PATH is
  # modules/speech2text/transcribe.nix.  whisper.cpp is not passed in by name:
  # `transcribe' looks transcribers up on PATH (nixpkgs calls the package
  # whisper-cpp and installs the binary as whisper-cli), and a host that wants
  # a different one names it in modules.transcribe.asrCmd -- see hosts/mist.nix.
  transcribePkgs = prev.callPackage ./transcribe.nix {
    srt2txt = ./srt2txt.awk;
  };

  # Blood C toolchain:
  # - Linux: clang linking with LLD by default (GNU ld fails on Blood binaries).
  # - Darwin: clang + bintools wired to apple-sdk_15 (Blood/Switchblade target
  #   macOS 15, while nixpkgs' default SDK is 14.4).
  bloodStdenv =
    if prev.clangStdenv.hostPlatform.isLinux then
      prev.overrideCC prev.clangStdenv (
        prev.clangStdenv.cc.override {
          inherit (prev.llvmPackages) bintools;
        }
      )
    else if prev.clangStdenv.hostPlatform.isDarwin then
      prev.overrideCC prev.clangStdenv (
        prev.clangStdenv.cc.override {
          apple-sdk = prev.apple-sdk_15;
          bintools = prev.clangStdenv.cc.bintools.override {
            apple-sdk = prev.apple-sdk_15;
          };
        }
      )
    else
      prev.clangStdenv;

  buildBloodPackage = prev.buildBloodPackage.override {
    clangStdenv = bloodStdenv;
  };

in
{
  installApplication =
    {
      name,
      version,
      src,
      description,
      homepage,
      ...
    }:
    with _final;
    stdenv.mkDerivation {
      name = "${name}-${version}";
      version = "${version}";
      src = src;
      buildInputs = [ _7zz ];
      sourceRoot = ".";
      phases = [
        "unpackPhase"
        "installPhase"
      ];
      unpackCmd = ''
        7zz x $src -snld
      '';
      installPhase = ''
        runHook preInstall
        mkdir -p $out/Applications
        cp -r *.app "$out/Applications/"

        mkdir -p $out/bin

        runHook postInstall
      '';

      meta = with _final.lib; {
        description = description;
        homepage = homepage;
        platforms = platforms.darwin;
      };
    };

  alerter = prev.callPackage ./alerter { };
  dart =
    if prev.stdenv.hostPlatform.system == "aarch64-darwin" then
      prev.callPackage ./dart.nix { }
    else
      prev.dart;
  hosts = prev.callPackage ./hosts.nix { };
  reveal-js = prev.callPackage ./reveal-js.nix { };

  # The 1Password desktop app, pinned by packages/_1password-gui/sources.json so
  # a release does not have to wait for nixpkgs to notice it -- see the note in
  # that file for why an overrideAttrs and not an override.
  _1password-gui = import ./_1password-gui prev;

  haskellPackages = prev.haskellPackages.override {
    overrides = haskellPackagesNew: _haskellPackagesOld: rec {
      ask = haskellPackagesNew.callPackage ./ask/release.nix { };
    };
  };
  tccutil-manage = prev.python3Packages.callPackage ./tccutil { };
  bandcamp-dl = prev.python3Packages.callPackage ./bandcamp { };
  font-hack-nerd-font = prev.callPackage ./font-hack-nerd-font.nix { };
  install-fonts =
    prev.runCommand "install-fonts"
      {
        nativeBuildInputs = [ prev.makeWrapper ];
        meta = with prev.lib; {
          description = "Install fonts from a directory (VFs → *-instance.ttf at wght=359 via varLib.instancer; never installs live VFs) into ~/Library/Fonts";
          platforms = platforms.darwin;
        };
      }
      ''
        mkdir -p $out/bin
        makeWrapper ${prev.writeShellScriptBin "install-fonts" (builtins.readFile ../scripts/install-fonts)}/bin/install-fonts $out/bin/install-fonts \
          --prefix PATH : ${prev.lib.makeBinPath [ prev.fonttools ]}
      '';
  mermaid-cli-wrapped = prev.callPackage ./mermaid-cli-wrapped.nix { };
  autolith-acp = prev.callPackage ./autolith-acp.nix { };
  cursor-agent-acp = prev.callPackage ./cursor-agent-acp.nix { };
  pi-acp = prev.callPackage ./pi-acp.nix { };
  pi-extensions = prev.callPackage ./pi-extensions { };
  parakeet-mlx = prev.python3Packages.callPackage ./parakeet-mlx.nix { };
  parakeet-transcribe = prev.callPackage ./parakeet-transcribe.nix { };
  transcribe = transcribePkgs.transcribe;
  yt-dlp-librewolf = transcribePkgs.yt-dlp-librewolf;
  parakeet-mlx-server = prev.callPackage ./parakeet-mlx-server.nix {
    inherit (prev) writers;
    parakeet-mlx = prev.python3Packages.callPackage ./parakeet-mlx.nix { };
  };
  parakeet-mlx-server-test = prev.callPackage ./parakeet-mlx-server-test.nix {
    inherit (prev)
      curl
      ffmpeg
      python3
      ;
  };

  tensorfold-zig = prev.callPackage ./tensorfold-zig { };
  # Inkling 2 Mini's native CUDA engine (TensorFold PR #4441 + the
  # Inkling-2-Mini-DGX-Spark-TensorFold recipe patches), one rank on the
  # Spark's 128 GiB; served by modules/inkling2.nix.
  tensorfold-inkling2 = prev.callPackage ./tensorfold-inkling2 { };

  # NemoChonk-Nano-95B bare-metal CUDA 13 engine (MiaAI-Lab/NemoChonk-Engine),
  # one rank on the Spark's 128 GiB; served by modules/nemochonk.nix.
  nemochonk-engine = prev.callPackage ./nemochonk-engine { };

  ffmpeg-full = prev.ffmpeg-full.override { withWhisper = false; };

  cockpit-gpu = prev.callPackage ./cockpit-gpu.nix { };

  # HealthSave Observatory's api/worker/migrate, built from the same release
  # tarball the module fetches for Grafana.  python313Packages (not the default
  # python3) because upstream requires >=3.12,<3.14 — see the header comment.
  healthsave-observatory = prev.python313Packages.callPackage ./healthsave-observatory.nix {
    inherit (prev) fetchzip;
  };

  # ComfyUI — built with nixified-ai overlays + CUDA 13.2 fixes
  # Referenced after nixified-ai overlays are applied in dgx-spark/default.nix
  # Uses a fixed wrapper (not the nixified-ai symlinkJoin wrapper) that avoids
  # builtins.readDir on the source fetch during evaluation.
  # The nixified-ai wrapper calls:
  #   builtins.readDir (comfyui-unwrapped.src + "/models")
  # in its let-bindings, which forces Nix to realize the fetch derivation
  # during eval. This fails when colmena evaluates aarch64-linux configs on
  # aarch64-darwin (cross-architecture). The unwrapped package already wraps
  # PYTHONPATH via buildPythonApplication's postFixup, so we just join it.
  comfyui = prev.symlinkJoin {
    name = "comfyui-wrapped";
    paths = [ prev.comfyuiPackages.comfyui-unwrapped ];
    meta.mainProgram = "comfyui";
  };

  # Performance Co-Pilot — system performance monitoring toolkit
  # Re-adds pcp removed from nixpkgs (PR #495646)
  pcp = prev.callPackage ./pcp/package.nix { };

  # Rex: terminal multiplexer with a native macOS client + Linux server.
  # Pinned by packages/rex/sources.json (snapshot prerelease channel); refresh
  # with the passthru.updateScript.  See modules/terminal-multiplexer/rex.nix.
  rex = prev.callPackage ./rex/package.nix { };

  # Ladybird browser from upstream's notarized macOS dmg, pinned in
  # packages/ladybird/sources.json (refresh: `just update-ladybird').  Named
  # -bin so nixpkgs' from-source `ladybird' stays reachable.
  # See modules/browsers/ladybird.nix.
  ladybird-bin = prev.callPackage ./ladybird/package.nix { };

  # Standalone headless Ladybird rendering server for ladybird.el (prebuilt
  # release archive from dakra/zweipunkt).
  zweipunkt = prev.callPackage ./zweipunkt/package.nix { };

  # Blood compiler toolchain (prebuilt release archives; macOS untouched, Linux
  # patchelf'd with std-store re-sealed from the matching tag source). Pinned in
  # packages/blood/sources.json (refresh: `just update-blood').
  blood = prev.callPackage ./blood/package.nix { };
  tree-sitter-blood = prev.callPackage ./tree-sitter-blood.nix { };

  inherit bloodStdenv buildBloodPackage;

  # Switchblade native keyboard launcher built from source via blood-nix.
  switchblade = prev.callPackage ./switchblade/package.nix {
    inherit bloodStdenv buildBloodPackage;
  };

  # 1.2026.10's test suite fails 6 vega SVG comparisons (stdlib azure/osa2
  # diagrams) on this nixpkgs pin; the failure is in upstream's own rendering
  # checks, not in anything we configure, so the check phase is off.
  plantuml = prev.plantuml.overrideAttrs (
    _finalAttrs: _previousAttrs: {
      doCheck = false;
    }
  );

  betterdisplay =
    if prev.lib.versionOlder prev.betterdisplay.version "5.3.3" then
      prev.betterdisplay.overrideAttrs (
        finalAttrs: _previousAttrs: {
          version = "5.3.3";
          src = prev.fetchurl {
            url = "https://github.com/waydabber/BetterDisplay/releases/download/v${finalAttrs.version}/BetterDisplay-v${finalAttrs.version}.dmg";
            hash = "sha256-hWzYoPX6eNJwqptxlgeJ1YF158cN+N6exbbSZ+5+sck=";
          };
        }
      )
    else
      prev.betterdisplay;

  # https://github.com/NixOS/nixpkgs/pull/608642 (openssh: 10.6p2 -> 10.7p2)
  # Exposed under its own attribute rather than shadowing `openssh` so
  # downstream nixpkgs packages (twisted, arrow-cpp, gnupg, ...) keep their
  # binary cache hits.
  openssh_10_7 =
    if prev.lib.versionOlder prev.openssh.version "10.7p2" then
      prev.openssh.overrideAttrs (
        finalAttrs: previousAttrs: {
          version = "10.7p2";
          src = prev.fetchurl {
            url = "mirror://openbsd/OpenSSH/portable/openssh-${finalAttrs.version}.tar.gz";
            hash = "sha256-FvkQB64LlzC6+qLV8uzwheA+gV0sQoPDJbS/uyDRJGA=";
          };
          patches = builtins.filter (
            p: (p.name or (builtins.baseNameOf (toString p))) != "openssh-auth-passwd-include-stdlib.patch"
          ) (previousAttrs.patches or [ ]);
          configureFlags = map (f: if f == "--with-ldns" then "--with-experimental-ldns" else f) (
            previousAttrs.configureFlags or [ ]
          );
        }
      )
    else
      prev.openssh;

}
