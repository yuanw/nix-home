{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.editors.emacs;
  # The Home Manager copy of Emacs.app keeps a stable path across rebuilds, so
  # macOS TCC grants (Full Disk Access, etc.) survive a generation change.
  emacsApp = "${config.my.homeDirectory}/Applications/Home Manager Apps/Emacs.app/Contents/MacOS/Emacs";
  # The daemon is configured and byte-compiled into the Emacs the library
  # installs, so its store path is what says "the config changed".  Not used to
  # launch Emacs.
  emacsPackage = config.home-manager.users.${config.my.username}.emacs.finalPackage;
  # alerter instead of `osascript -e 'display notification'`: it posts as a real
  # sender app (--sender, default com.apple.Terminal) rather than as osascript,
  # and --timeout bounds the wait -- alerter otherwise blocks until the alert is
  # clicked or closed. --group makes a repeat replace the live one, which matters
  # because KeepAlive re-runs this script.
  alerter = "${pkgs.alerter}/bin/alerter";
in
with lib;
{
  config = mkIf cfg.enableService {
    launchd.user.agents.emacs.path = [
      config.environment.systemPath
      "${config.my.homeDirectory}/.nix-profile/bin"
    ];

    # nix-darwin reloads a user agent only when its plist differs from the one
    # in ~/Library/LaunchAgents (see nix-darwin modules/system/launchd.nix).
    # Since the launch path above is stable, the plist used to be identical
    # across rebuilds and the daemon kept running the old config forever; this
    # variable puts the Emacs build back into the plist so a switch restarts it.
    # XDG_RUNTIME_DIR gives socket-based tools (like ladybird.el) a short, stable
    # path that direnv/nix-shell's TMPDIR rewrites cannot push past macOS's
    # 104-byte sun_path limit.
    launchd.user.agents.emacs.environment = {
      EMACS_BUILD = "${emacsPackage}";
      XDG_RUNTIME_DIR = "/tmp/run-${config.my.username}";
    };

    launchd.user.agents.emacs.serviceConfig = {
      KeepAlive = true;
      # Judge the result by the server socket, not the exit code: KeepAlive can
      # restart this script while the old daemon still owns the socket, and that
      # duplicate `--fg-daemon` exits 1 with a perfectly live server. Log is
      # appended so a failed run's output survives the retry.
      ProgramArguments = [
        "/bin/zsh"
        "-c"
        ''
          notify() { ${alerter} --title "Emacs Launch" --group emacs-launch --timeout 5 --message "$1"; }
          {
            [[ -s "${config.my.homeDirectory}/.wk/profile" ]] && source "${config.my.homeDirectory}/.wk/profile"
            # direnv/nix-shell (and anything profile.local sources) can rewrite
            # XDG_RUNTIME_DIR, so pin it for the rest of this script and for the
            # Emacs we launch -- derive the socket path from this literal, never
            # from whatever the environment happens to hold.
            export XDG_RUNTIME_DIR="/tmp/run-${config.my.username}"
            mkdir -p -m 0700 "$XDG_RUNTIME_DIR" && chmod 700 "$XDG_RUNTIME_DIR"
            sock="$XDG_RUNTIME_DIR/emacs/server"
            client="${emacsPackage}/bin/emacsclient"
            # A second Emacs can never take the socket: if something already
            # answers there (a hand-started `emacs', or the daemon KeepAlive is
            # racing with), `--fg-daemon' reloads the whole config, fails
            # server-start and exits -- and KeepAlive relaunches it forever.
            # Wait for that server to go away instead of burning a boot per try.
            # Bounded: if it still answers after a few attempts (a stale daemon
            # from a previous build, or an unresponsive GUI), quit it and start
            # the current build.
            # The log line is what tells a wait apart from a hung start.
            # `-a false' so emacsclient never launches ALTERNATE_EDITOR or a
            # background daemon (`-a ""' starts `emacs --daemon').
            if "$client" -s "$sock" -a false -e nil >/dev/null 2>&1; then
              echo "$(date): Emacs server already answers on $sock, waiting for it to exit."
              tries=0
              while "$client" -s "$sock" -a false -e nil >/dev/null 2>&1; do
                tries=$((tries + 1))
                if [ "$tries" -ge 4 ]; then
                  echo "$(date): Emacs server still answering after $((tries * 30))s, quitting it."
                  notify "Quitting unresponsive Emacs"
                  "$client" -s "$sock" -a false -e '(kill-emacs)' >/dev/null 2>&1
                  sleep 5
                  break
                fi
                sleep 30
              done
            fi
            notify "Attempting to start Emacs..."
            /bin/wait4path "${emacsApp}" && {
              "${emacsApp}" --fg-daemon
              if [ -S "$sock" ]; then
                notify "Emacs has started."
              else
                notify "Failed to start Emacs." >&2
              fi
            }
          } &>> /tmp/emacs.log
        ''
      ];
      StandardErrorPath = "/tmp/emacs-error.log";
      StandardOutPath = "/tmp/emacs.log";
    };
  };
}
