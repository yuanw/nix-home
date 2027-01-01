# macOS: nixpkgs LibreWolf via Home Manager Apps with enterprise policies.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.browsers.librewolf;
  inherit (pkgs.stdenv.hostPlatform) isDarwin;

  searchPolicies = import ../../packages/librewolf-search-policies.nix;
  privacyPolicies = import ../../packages/librewolf-privacy-policies.nix;

  enterprisePolicies = lib.foldl' lib.recursiveUpdate { } [
    {
      DontCheckDefaultBrowser = true;
      DisablePocket = true;
      DisableAppUpdate = true;
      DisableTelemetry = true;
    }
    searchPolicies
    privacyPolicies
    cfg.darwinExtraPolicies
  ];

  # Policies first, then restore Mach-O as CFBundleExecutable so
  # `/usr/bin/open https://…` / NSWorkspace GURL reach the running app.
  withGurlFix = pkgs.callPackage ../../packages/librewolf-macos-gurl.nix { };

  librewolfPkg = withGurlFix (
    pkgs.librewolf.override {
      extraPolicies = enterprisePolicies;
    }
  );

  hmLibrewolfApp = "${config.my.homeDirectory}/Applications/Home Manager Apps/LibreWolf.app";
  # After the GURL fix this is the Mach-O again (not the bash wrapper).
  hmLibrewolfExe = "${hmLibrewolfApp}/Contents/MacOS/librewolf";
  identity = config.modules.neru.signingIdentity;
in
{
  options.modules.browsers.librewolf.darwinBrowserExe = lib.mkOption {
    type = lib.types.str;
    readOnly = true;
    visible = false;
    description = "LibreWolf Mach-O binary when installed via Home Manager on macOS.";
  };

  config = lib.mkIf (cfg.enable && isDarwin) {
    modules.browsers.librewolf.pkg = librewolfPkg;
    modules.browsers.librewolf.darwinBrowserExe = hmLibrewolfExe;

    # Re-sign LibreWolf.app with the local self-signed certificate so macOS
    # Local Network privacy (NECP) pins the grant to the certificate instead of
    # an ad-hoc linker cdhash that changes on every rebuild (same pattern as
    # modules/terminal/codesign-darwin.nix). Omit --identifier so --deep keeps
    # each nested helper app's own CFBundleIdentifier while binding Info.plist
    # (org.nixos.librewolf) into the outer bundle signature.
    system.activationScripts.postActivation.text = lib.mkIf (identity != "") (
      lib.mkAfter ''
        echo "re-signing LibreWolf.app for a stable Local Network grant..."
        KC=/Library/Keychains/nix-selfsign.keychain-db
        APP='${hmLibrewolfApp}'
        security list-keychains -d system -s "$KC" /Library/Keychains/System.keychain
        security list-keychains -s "$KC" /Library/Keychains/System.keychain
        if [ ! -d "$APP" ]; then
          echo "  skipped: $APP not installed"
        elif ! security find-identity -v -p codesigning | grep -qF '${identity}'; then
          echo "WARN: identity '${identity}' not in $KC" >&2
          echo "      run 'just neru-selfsign-cert'; LibreWolf stays ad-hoc and its" >&2
          echo "      Local Network grant will keep dying on rebuild." >&2
        else
          security unlock-keychain -p "" "$KC"
          chmod -R u+w "$APP"
          codesign --force --deep --sign '${identity}' --timestamp=none "$APP" \
            || echo "WARN: codesign of LibreWolf.app failed" >&2
          codesign --verify --deep --verbose=2 "$APP" \
            || echo "WARN: LibreWolf.app does not verify" >&2
        fi
      ''
    );
  };
}
