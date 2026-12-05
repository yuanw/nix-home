{ ... }:
{

  flake.myModules = {
    common.imports = [
      ./_1password.nix
      ./agenix.nix
      ./ai.nix
      ./browsers/default.nix
      ./browsers/chromium.nix
      ./browsers/librewolf.nix
      ./browsers/tor.nix
      ./catppuccin.nix
      ./coding-agents/agent-cat
      ./coding-agents/antigravity-cli.nix
      ./coding-agents/cursor
      ./coding-agents/hermes-agent.nix
      ./coding-agents/hunk.nix
      ./coding-agents/mics-skills.nix
      ./coding-agents/open-code-review.nix
      ./coding-agents/pi
      ./common.nix
      ./nix-custom-conf.nix
      ./dev/agda.nix
      ./dev/ask.nix
      ./dev/dart.nix
      ./dev/gcloud.nix
      ./dev/go.nix
      ./dev/haskell.nix
      ./dev/haxe.nix
      ./dev/idris2.nix
      ./dev/java.nix
      ./dev/julia.nix
      ./dev/kotlin.nix
      ./dev/lean.nix
      ./dev/node.nix
      ./dev/playwright.nix
      ./dev/podman.nix
      ./dev/python.nix
      ./dev/racket.nix
      ./dev/scheme.nix
      ./dev/zig.nix
      ./editor/emacs
      ./editor/emacs/lib.nix
      ./helix.nix
      ./settings.nix
      ./speech2text/speak2text.nix
      ./speech2text/transcribe.nix
      ./terminal
      ./terminal/h.nix
      ./terminal-multiplexer/rex.nix
      ./terminal-multiplexer/tmux.nix
      ./terminal-multiplexer/zellij.nix
      ./typing
      ./vicinae
    ];

    linux.imports = [
      ./cockpit.nix
      ./mullvad.nix
      ./qmk.nix
      ./nixos_system.nix
      ./services/monitoring/pcp.nix
      ./wm/xmonad.nix
    ];
    darwin.imports = [
      ./betterdisplay.nix
      ./launchd.nix
      ./browsers/librewolf-darwin.nix
      ./browsers/browser-cli-darwin.nix
      ./browsers/ladybird.nix
      ./coding-agents/hermes-agent-darwin.nix
      ./coding-agents/meridian-darwin.nix
      ./brew.nix
      ./health.nix
      ./editor/emacs/emacs-macos.nix
      ./wm/omniwm.nix
      ./wm/yabai.nix
      ./login-items.nix
      ./macintosh.nix
      ./mouseless
      ./neru
      ./nix-casks.nix
      ./terminal/codesign-darwin.nix
    ];
  };

}
