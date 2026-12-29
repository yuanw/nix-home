# Restore the Mach-O as LibreWolf.app's CFBundleExecutable.
#
# nixpkgs' firefox wrapper renames the real binary to `.librewolf-old` and
# replaces `Contents/MacOS/librewolf` with a bash makeWrapper script. While that
# instance is running, Launch Services `/usr/bin/open https://…` only focuses
# the app — the GURL Apple Event never opens the tab. AppleScript
# `open location` still works; a Mach-O CFBundleExecutable makes GURL work too.
#
# MOZ_* that the shell wrapper exported move into Info.plist LSEnvironment.
# The bash wrapper is kept as `librewolf-nix-wrapper` for debugging; `bin/`
# still uses the nixpkgs wrapper for CLI launches.
{
  python3,
  writeText,
}:
librewolf:
let
  patchPlist = writeText "librewolf-lsenvironment.py" ''
    import plistlib
    import sys

    path = sys.argv[1]
    with open(path, "rb") as f:
        plist = plistlib.load(f)
    plist["LSEnvironment"] = {
        "MOZ_APP_LAUNCHER": "librewolf",
        "MOZ_LEGACY_PROFILES": "1",
    }
    with open(path, "wb") as f:
        plistlib.dump(plist, f)
  '';
in
librewolf.overrideAttrs (old: {
  nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ python3 ];
  buildCommand = old.buildCommand + ''
    mac="$out/Applications/LibreWolf.app/Contents/MacOS"
    exe="$mac/librewolf"
    oldExe="$mac/.librewolf-old"
    if [ -e "$oldExe" ] && [ -e "$exe" ] && head -c 2 "$exe" | grep -q '#!'; then
      echo "librewolf-macos-gurl: restoring Mach-O as CFBundleExecutable"
      mv "$exe" "$mac/librewolf-nix-wrapper"
      mv "$oldExe" "$exe"
      chmod +x "$exe"

      # Info.plist is usually a symlink into the unwrapped store path.
      info="$out/Applications/LibreWolf.app/Contents/Info.plist"
      if [ -L "$info" ]; then
        cp --remove-destination "$(readlink -f "$info")" "$info"
      fi
      chmod u+w "$info"
      python3 ${patchPlist} "$info"
    else
      echo "librewolf-macos-gurl: skip (no bash-wrapped Contents/MacOS/librewolf)" >&2
    fi
  '';
  meta = (old.meta or { }) // {
    description =
      (old.meta.description or "LibreWolf") + " (Darwin GURL handoff: Mach-O CFBundleExecutable)";
  };
})
