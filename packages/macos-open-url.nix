# Fix URL opens on macOS when nix-wrapped LibreWolf (or Firefox) is the default
# browser. Their Contents/MacOS/<name> is a bash makeWrapper script around
# `.<name>-old`, so Launch Services drops the GURL Apple Event and
# `/usr/bin/open https://…` only focuses the already-running app.
#
# AppleScript `open location` still delivers the URL. This package:
# - `open-url` — explicit helper / $BROWSER target
# - `open` — PATH shadow of /usr/bin/open that intercepts URL-only invocations
#   (http/https/etc.) and passes everything else through to the real open(1).
{
  lib,
  symlinkJoin,
  writeShellApplication,
}:

let
  open-url = writeShellApplication {
    name = "open-url";
    text = ''
      if [ "$#" -eq 0 ]; then
        echo "usage: open-url URL|FILE..." >&2
        exit 2
      fi

      opened=0
      for arg in "$@"; do
        case "$arg" in
          -*)
            # Tools sometimes pass browser flags ($BROWSER --new-window URL).
            continue
            ;;
          *://*)
            osascript -e 'on run argv' -e 'open location (item 1 of argv)' -e 'end run' -- "$arg"
            opened=1
            ;;
          *)
            /usr/bin/open -- "$arg"
            opened=1
            ;;
        esac
      done

      if [ "$opened" -eq 0 ]; then
        echo "open-url: no URL or file in: $*" >&2
        exit 2
      fi
    '';
  };

  # Shadow `open` on PATH. Intercept when the user/tool is opening URL scheme
  # args without forcing a different app via -a/-b; otherwise defer to /usr/bin/open.
  open = writeShellApplication {
    name = "open";
    text = ''
      original=("$@")

      app=""
      bundle=""
      urls=()
      others=()
      # Flags that mean "not a plain URL open" → always passthrough.
      force_passthrough=0

      while [ "$#" -gt 0 ]; do
        case "$1" in
          -a)
            shift
            app="''${1:-}"
            [ "$#" -gt 0 ] && shift
            ;;
          -b)
            shift
            bundle="''${1:-}"
            [ "$#" -gt 0 ] && shift
            ;;
          -u)
            shift
            urls+=("''${1:-}")
            [ "$#" -gt 0 ] && shift
            ;;
          -e | -t | -f | -R | --stdin | -s)
            # Edit/text/stdin/reveal — real open(1) territory.
            force_passthrough=1
            break
            ;;
          --args)
            # App argv follows; do not reinterpret.
            force_passthrough=1
            break
            ;;
          -*)
            shift
            ;;
          *://*)
            urls+=("$1")
            shift
            ;;
          *)
            others+=("$1")
            shift
            ;;
        esac
      done

      librewolf_target=0
      case "$app" in
        *[Ll]ibre[Ww]olf*) librewolf_target=1 ;;
      esac
      case "$bundle" in
        *librewolf* | *LibreWolf*) librewolf_target=1 ;;
      esac

      if [ "$force_passthrough" -eq 0 ] \
        && [ "''${#urls[@]}" -gt 0 ] \
        && [ "''${#others[@]}" -eq 0 ] \
        && { [ -z "$app" ] && [ -z "$bundle" ] || [ "$librewolf_target" -eq 1 ]; }; then
        for url in "''${urls[@]}"; do
          osascript -e 'on run argv' -e 'open location (item 1 of argv)' -e 'end run' -- "$url"
        done
        exit 0
      fi

      exec /usr/bin/open "''${original[@]}"
    '';
  };
in
symlinkJoin {
  name = "macos-open-url";
  paths = [
    open-url
    open
  ];
  meta = {
    description = "macOS open(1)/open-url helpers that deliver http(s) URLs to nix-wrapped LibreWolf";
    platforms = lib.platforms.darwin;
  };
}
