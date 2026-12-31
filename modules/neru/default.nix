{
  config,
  inputs',
  lib,
  ...
}:

with lib;
let
  cfg = config.modules.neru;
  pkg = inputs'.neru.packages.default;
  configFile = "${config.my.homeDirectory}/.config/neru/config.toml";
  # Where the signed bundle lives. nix-darwin mirrors /Applications from
  # environment.systemPackages into this directory. Re-signing here keeps the
  # Accessibility grant bound to our self-signed certificate across rebuilds.
  signedApp = "/Applications/Nix Apps/NeruBlood.app";
  executable =
    if cfg.signingIdentity != "" then
      "${signedApp}/Contents/MacOS/neru-blood"
    else
      "${pkg}/Applications/NeruBlood.app/Contents/MacOS/neru-blood";
in
{
  options.modules.neru = {
    enable = mkEnableOption "neru (neru-blood Recursive Grid & Scroll)";

    signingIdentity = mkOption {
      type = types.str;
      default = "Nix Self-Signed Codesign";
      description = ''
        Codesigning identity used to re-sign NeruBlood.app so that its designated
        requirement is bound to a certificate instead of a cdhash. Set to ""
        to install NeruBlood unsigned-and-adhoc, which means macOS drops the
        Accessibility grant on every rebuild and re-prompts. Create the
        identity once with: just neru-selfsign-cert
      '';
    };
  };

  config = mkIf cfg.enable {
    environment.systemPackages = [ pkg ];

    system.activationScripts.postActivation.text = mkIf (cfg.signingIdentity != "") (mkAfter ''
      echo "re-signing NeruBlood.app for a stable Accessibility grant..."
      KC=/Library/Keychains/nix-selfsign.keychain-db
      APP='${signedApp}'
      security list-keychains -d system -s "$KC" /Library/Keychains/System.keychain
      security list-keychains -s "$KC" /Library/Keychains/System.keychain
      if ! security find-identity -v -p codesigning | grep -qF '${cfg.signingIdentity}'; then
        echo "ERROR: codesigning identity '${cfg.signingIdentity}' not found in $KC" >&2
        echo "       run 'just neru-selfsign-cert', or set modules.neru.signingIdentity to \"\"" >&2
        exit 1
      fi
      security unlock-keychain -p "" "$KC"
      chmod -R u+w "$APP"
      codesign --force --deep --sign '${cfg.signingIdentity}' \
        --entitlements "$APP/Contents/Resources/NeruBlood.entitlements" \
        --options runtime --timestamp=none "$APP"
      codesign --verify --verbose=2 "$APP"
      uid="$(id -u '${config.my.username}')"
      launchctl kickstart -k "gui/$uid/org.nixos.neru-blood" || true
    '');

    launchd.user.agents.neru-blood = {
      serviceConfig = {
        ProgramArguments = [
          executable
          "launch"
          "--config"
          configFile
        ];
        RunAtLoad = true;
        KeepAlive = true;
        ProcessType = "Interactive";
        StandardOutPath = "/tmp/neru-blood.log";
        StandardErrorPath = "/tmp/neru-blood.err.log";
      };
    };

    home-manager.users.${config.my.username} =
      hm@{ ... }:
      {
        xdg.configFile."neru/config.toml".source =
          hm.config.lib.file.mkOutOfStoreSymlink "${config.my.nixHomeDirectory}/modules/neru/config.toml";
      };
  };
}
