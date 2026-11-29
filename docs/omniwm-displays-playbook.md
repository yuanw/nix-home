# OmniWM + BetterDisplay Multi-Monitor Playbook

How to set up declarative macOS displays and OmniWM workspace/app routing on a different machine (for example, a work laptop with different external monitors) without hardcoding per-Mac display UUIDs.

## How the Pieces Fit Together

There are four layers, each doing one job:

1. **Physical display geometry (`modules.betterdisplay.displays` -> `betterdisplay-apply-layout`)**
   Enforces resolution, HiDPI, rotation, main display, and placement via `betterdisplaycli` (`modules/betterdisplay.nix`).
2. **Logical desk topology (`modules.wm.omniwm.routingMonitors`)**
   Tells OmniWM which monitor is left/center/right (`gridColumn`, `gridRow`) for `focus-monitor` and `move-to-monitor`—independent of macOS Display arrangement coordinates.
3. **Workspace-to-display pinning (`modules.wm.omniwm.workspaceMonitors`)**
   Pins workspaces `1`..`9` to display **names** (e.g. `"DELL U2723QE"`) or roles (`"main"`, `"secondary"`, `"tertiary"`).
4. **App-to-workspace routing (`modules.wm.omniwm.extraAppRules` / `settings.toml`)**
   OmniWM `appRules` assign apps to a **workspace** (`assignToWorkspace`), not directly to a display name. Routing an app to a new display is therefore a two-link chain:

```text
App (bundleId)
  -> appRule.assignToWorkspace ("4")
    -> workspaceMonitors[3] (name = "DELL U2723QE")
      -> omniwm-sync-displays (name -> this Mac's displayUUID)
```

At every `just switch` and on every OmniWM `display-changed` event (`launchd.user.agents.omniwm-display-sync`), `omniwm-sync-displays` queries `betterdisplaycli get -identifiers` and `omniwmctl query displays`, caches `(name -> UUID)` in `~/.local/state/omniwm/display-uuids.json` (so undocked switches keep your docked UUIDs), and patches both `[[workspaces]]` and `[[routing.arrangements]]` in `~/.config/omniwm/settings.toml`.

---

## Playbook 1: Setting Up a Different Mac (Different Screens)

### Step 1 — Enable both modules and switch once

In `hosts/<host>.nix` (e.g. `hosts/wk01174.nix`), make sure both modules are enabled:

```nix
modules = {
  betterdisplay.enable = true;
  wm.omniwm.enable = true;
};
```

Run `just switch` once so:

- BetterDisplay is installed at `~/Applications/Home Manager Apps/BetterDisplay.app`.
- `betterdisplaycli` and `omniwm-sync-displays` are on `PATH`.

If BetterDisplay was already running from an older `/Applications/Nix Casks` install, quit and relaunch it once so the new app bundle is the running process. In BetterDisplay **Settings -> Integration**, confirm **Command Line** integration is enabled (and activate Pro if you use rotation or resolution/main protection).

### Step 2 — Inspect the new machine's displays

Plug in all displays you want to declare and run:

```bash
# List every connected display's name, hardware serial, and UUID
betterdisplaycli get -identifiers \
  | sed '1s/^/[/;$s/$/]/' \
  | jq '.[] | select(.deviceType == "Display" or .deviceType == "VirtualScreen") | {name, originalName, productName, alphanumericSerial, UUID}'
```

Inspect each display's current geometry so you can copy working values into Nix:

```bash
for d in "DELL U2723QE" "Studio Display" "Built-in Retina Display"; do
  printf '=== %s ===\n' "$d"
  for p in main resolution hiDPI rotation placement refreshRate; do
    printf '  %-12s %s\n' "$p" "$(betterdisplaycli get -name="$d" -"$p" 2>/dev/null || echo n/a)"
  done
done
```

Cross-check what OmniWM sees:

```bash
omniwmctl query displays --fields name,uuid,is-main,orientation,frame --format table
```

> **Note on identical monitors:** If two physical displays report the exact same `name` (e.g. two identical `"DELL U2723QE"` panels), use `alphanumericSerial` from `get -identifiers` in `modules.betterdisplay.displays` so `betterdisplaycli` targets each panel unambiguously. For OmniWM, two monitors with identical `name`s cannot be distinguished by name alone—in that case keep explicit `uuid` on those two entries in `workspaceMonitors` / `routingMonitors` (or give one a custom display name in BetterDisplay).

### Step 3 — Declare physical display geometry (`modules.betterdisplay.displays`)

Add a `displays` block to `hosts/<host>.nix`:

```nix
modules.betterdisplay = {
  enable = true;
  displays = {
    "Studio Display" = {
      main = true;
      resolution = "2560x1440";
      hiDPI = true;
      rotation = 0;
      placement = "0x0";
    };
    "DELL U2723QE" = {
      resolution = "1080x1920";
      hiDPI = true;
      rotation = 90;
      # Corner-only staircase placement (see note below).
      placement = "-1080x1440";
    };
    "Built-in Retina Display" = {
      resolution = "1728x1117";
      hiDPI = true;
      placement = "2560x-1117";
    };
  };
};
```

> **Corner-only staircase for OmniWM:** As noted in `modules/wm/readme.org`, OmniWM prefers macOS display arrangement to touch only at corners (not share full vertical/horizontal edges) so inactive-workspace windows parked off-screen do not bleed onto a neighboring display. With BetterDisplay's top-left logical coordinates (main at `0x0` with size `W x H`):
>
> - Left display of size `Lw x Lh`: bottom-left corner touch is `-${Lw}x${H}` (or top-left touch `-${Lw}x-${Lh}`).
> - Right display of size `Rw x Rh`: top-right corner touch is `${W}x-${Rh}` (or bottom-right `${W}x${H}`).
>
> You can also drag displays into the desired staircase in macOS System Settings once and copy the resulting `betterdisplaycli get -name="..." -placement` values straight into Nix.

`betterdisplay-apply-layout` checks each property before calling `set`, so already-matching displays cause zero modesets and disconnected displays are skipped automatically.

### Step 4 — Declare OmniWM desk topology and workspace pinning

In `hosts/<host>.nix`, set both `routingMonitors` (left-to-right desk order for `focus-monitor` / `move-to-monitor`) and `workspaceMonitors` (one entry per workspace in `modules/wm/omniwm/settings.toml`, currently 9):

```nix
modules.wm.omniwm = {
  enable = true;

  # Logical desk layout (left -> center -> right), independent of staircase placement.
  routingMonitors = [
    { name = "DELL U2723QE"; gridColumn = 0; gridRow = 0; }
    { name = "Studio Display"; gridColumn = 1; gridRow = 0; }
    { name = "Built-in Retina Display"; gridColumn = 2; gridRow = 0; }
  ];

  # Per-workspace pinning (1..9). No UUIDs needed: resolved live by omniwm-sync-displays.
  workspaceMonitors = [
    { type = "specificDisplay"; name = "Studio Display"; }          # 1
    { type = "specificDisplay"; name = "Studio Display"; }          # 2
    { type = "specificDisplay"; name = "DELL U2723QE"; }            # 3
    { type = "specificDisplay"; name = "DELL U2723QE"; }            # 4
    { type = "main"; }                                              # 5
    { type = "main"; }                                              # 6
    { type = "specificDisplay"; name = "DELL U2723QE"; }            # 7
    { type = "specificDisplay"; name = "Studio Display"; }          # 8
    { type = "specificDisplay"; name = "Built-in Retina Display"; } # 9
  ];
};
```

### Step 5 — Switch and verify

```bash
just switch
```

Verify that UUIDs were learned, cached, and patched into `~/.config/omniwm/settings.toml`:

```bash
cat ~/.local/state/omniwm/display-uuids.json
omniwmctl ping
omniwmctl query displays --fields name,uuid,is-main,active-workspace --format table
omniwmctl query workspaces --fields number,display,is-visible --format table
```

If you ever want to trigger layout enforcement or UUID sync manually:

```bash
betterdisplay-apply-layout
omniwm-sync-displays --apply-layout
```

---

## Playbook 2: Applying an App Rule to Land on a New Display Name

Because OmniWM routes apps to **workspaces** and pins **workspaces** to **displays**, sending an app to a new display name means:

1. Pick (or pin) a workspace on that display name in `workspaceMonitors`.
2. Add an app rule assigning the app's `bundleId` to that workspace.

### Step 1 — Find the app's `bundleId`

With the app open:

```bash
omniwmctl query windows --format json \
  | jq -r '.result.payload.windows[] | [.id, .app.name, .app.bundleId, .workspace.rawName, .display.name, .mode] | @tsv'
```

Or without launching OmniWM queries:

```bash
osascript -e 'id of app "Slack"'
# or
mdls -name kMDItemCFBundleIdentifier -r "/Applications/Slack.app"
```

### Step 2 — Check which workspace is pinned to the target display

Look at `workspaceMonitors` in `hosts/<host>.nix` (or `omniwmctl query workspaces --fields number,display --format table`). For example, suppose `"DELL U2723QE"` owns workspaces `"3"` and `"4"`.

### Step 3 — Generate a stable UUID for the rule

OmniWM requires a valid UUID on every `[[appRules]]` entry:

```bash
uuidgen
```

### Step 4 — Declare the rule in `hosts/<host>.nix` (`extraAppRules`)

Use `modules.wm.omniwm.extraAppRules` for host-specific routing (or edit `modules/wm/omniwm/settings.toml` directly if the rule should apply to every Mac):

```nix
modules.wm.omniwm = {
  enable = true;

  workspaceMonitors = [
    { type = "specificDisplay"; name = "Studio Display"; }          # 1
    { type = "specificDisplay"; name = "Studio Display"; }          # 2
    { type = "specificDisplay"; name = "DELL U2723QE"; }            # 3
    { type = "specificDisplay"; name = "DELL U2723QE"; }            # 4
    { type = "main"; }                                              # 5
    { type = "main"; }                                              # 6
    { type = "specificDisplay"; name = "DELL U2723QE"; }            # 7
    { type = "specificDisplay"; name = "Studio Display"; }          # 8
    { type = "specificDisplay"; name = "Built-in Retina Display"; } # 9
  ];

  extraAppRules = [
    # Overrides the shared template's Slack rule (which targeted workspace "3")
    # so Slack lands on workspace "4" -> "DELL U2723QE".
    {
      id = "2CB194B9-C90F-48E5-A03F-0E433A10DF55";
      bundleId = "com.tinyspeck.slackmacgap";
      assignToWorkspace = "4";
      layout = "tile";
    }
    # Host-only rule: route Zoom to workspace "9" -> "Built-in Retina Display".
    {
      id = "REPLACE-WITH-UUIDGEN-OUTPUT";
      bundleId = "us.zoom.xos";
      assignToWorkspace = "9";
      layout = "float";
    }
  ];
};
```

How merging works:

- A rule in `extraAppRules` with the same `id`—or a plain `bundleId` rule with no title/substring/AX filters—replaces the matching entry from `modules/wm/omniwm/settings.toml` so you do not end up with duplicate conflicting rules.
- Rules with additional matchers (`titleSubstring`, `titleRegex`, `appNameSubstring`, `axRole`, `axSubrole`) are appended alongside existing rules.
- Numeric fields (`minWidth`, `minHeight`, `initialContainerPrimarySpan`) must be floats (e.g. `800.0`, `0.5`).

### Step 5 — Switch and apply to already-open windows

Run `just switch`, then apply the rule to any windows that were already open (new windows match automatically):

```bash
# Re-apply rules to the currently focused window
omniwmctl rule apply --focused

# Or re-apply rules to every open window of a specific bundle ID
omniwmctl query windows --bundle-id com.tinyspeck.slackmacgap --fields id --format json \
  | jq -r '.result.payload.windows[].id' \
  | xargs -I{} omniwmctl rule apply --window {}
```

### Fast live iteration before committing to Nix

You can test a rule live before adding it to `hosts/<host>.nix`:

```bash
omniwmctl rule add \
  --bundle-id com.tinyspeck.slackmacgap \
  --assign-to-workspace 4 \
  --layout tile

omniwmctl rule apply --focused
omniwmctl query rules --format json
```

Live rules added via `omniwmctl rule add` are overwritten on the next `just switch` (because `mergetools` owns `appRules`), so copy rules you want to keep into `modules.wm.omniwm.extraAppRules` (or `modules/wm/omniwm/settings.toml`).

---

## Troubleshooting

- **`betterdisplaycli get -identifiers` returns empty:** BetterDisplay is not running, or CLI integration is turned off in BetterDisplay Settings -> Integration.
- **Old BetterDisplay version answers CLI after `just switch`:** `betterdisplaycli` talks over IPC to the running app process; quit and reopen BetterDisplay from `~/Applications/Home Manager Apps/BetterDisplay.app`.
- **`omniwmctl ping` fails / `settings.toml.corrupt` appears:** OmniWM rejects the whole file if a rule `id` is not a valid UUID or a float field lost its decimal point. Inspect `~/.config/omniwm/settings.toml.corrupt` and fix the Nix value before running `just switch`.
- **Inspect sync & WM logs:**
  - `/tmp/omniwm-display-sync.log`
  - `/tmp/omniwm.log` and `/tmp/omniwm.err.log`
  - `~/.local/state/omniwm/display-uuids.json`
