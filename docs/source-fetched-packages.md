# Source-Fetched Packages Inventory

Inventory of all Nix packages in this repository fetched directly from upstream sources (GitHub, GitLab, Gitea, PyPI, release archives, etc.) rather than nixpkgs, organized by how they are updated.

Last audited: `2026-12-05`

---

## 1. Manual Pins (Not Covered by `just nix-update`)

These packages are not updated automatically by `just nix-update` and must be bumped manually (or added to `packages/release.nix` + `justfile`).

### CLI, System & Desktop Packages

| Package | Current Pin | Fetcher | Upstream Source | Definition | Notes |
| :--- | :--- | :--- | :--- | :--- | :--- |
| `agnix` | `0.16.5` (`v0.16.5`) | `fetchFromGitHub` | `github:avifenesh/agnix` | `packages/default.nix` | Also pins `cargoHash` |
| `calibre_mac` | `8.4.0` | `fetchurl` | `https://download.calibre-ebook.com/8.4.0/calibre-8.4.0.dmg` | `packages/default.nix` | macOS `.dmg` |
| `go-jira` | `unstable-2025-11-27` (`748b7d5`) | `fetchFromGitHub` | `github:go-jira/jira` | `modules/common.nix` | Overlay override |
| `jiratui` | `unstable-2025-11-27` (`fc97e1d`) | `fetchFromGitHub` | `github:whyisdifficult/jiratui` | `modules/common.nix` | Overlay override |
| `alerter` | `26.5` | `fetchurl` | `github:vjeantet/alerter` (release `.zip`) | `packages/alerter/default.nix` | |
| `ask` | `0.1.0.0` (`51ee4b6`) | `fetchFromGitHub` | `github:msp-strath/ask` | `packages/ask/release.nix` | Haskell package |
| `bandcamp-dl` | `1.0.0.dev1` (`0bf086b`) | `fetchFromGitHub` | `github:Evolution0/bandcamp-dl` | `packages/bandcamp/default.nix` | Maintained fork |
| `unicode-slugify` | `0.1.5` | `fetchPypi` | PyPI `unicode-slugify` | `packages/bandcamp/unicode-slugify.nix` | Dependency of `bandcamp-dl` |
| `cockpit-gpu` | `0.0.0` (`3cb1708`) | `fetchFromGitHub` | `github:binbinsh/cockpit-gpu` | `packages/cockpit-gpu.nix` | |
| `configarr` | `1.39.2` | `fetchurl` | `github:raydak-labs/configarr` (`linux-x64.tar.xz`) | `packages/configarr.nix` | |
| `dart` | `2.19.6` | `fetchurl` | `storage.googleapis.com/dart-archive` (`macos-arm64`) | `packages/dart.nix` | |
| `font-hack-nerd-font` | `3.4.0` | `fetchurl` | `github:ryanoasis/nerd-fonts` (`Hack.zip`) | `packages/font-hack-nerd-font.nix` | |
| `healthsave-observatory` | `1.1.0` | `fetchzip` / `fetchurl` | `github:umutkeltek/healthsave-observatory` | `packages/healthsave-observatory.nix`, `modules/healthsave-observatory.nix` | Module also fetches `config.yaml.example` from same tag |
| `timescaledb` | `2.32.0` | `fetchFromGitHub` | `github:timescale/timescaledb` | `modules/healthsave-observatory.nix` | Inline in module |
| `StevenBlack-hosts` | `3.9.30` | `fetchFromGitHub` | `github:StevenBlack/hosts` | `packages/hosts.nix` | |
| `ical-buddy` | `1.10.1` | `fetchFromGitHub` | `github:dkaluta/icalBuddy64` | `packages/ical-buddy.nix` | Currently commented out in `packages/default.nix` |
| `ladybird-emacs` | `0-unstable-2026-11-24` (`51afc35`) | `fetchFromGitHub` / `fetchurl` | `github:dakra/ladybird` + `github:llvm/llvm-project` | `packages/ladybird-emacs/package.nix` | Also pins `cargoDeps` |
| `pcp` | `7.1.1-unstable-2026-03-28` (`fd1045a`) | `fetchFromGitHub` | `github:performancecopilot/pcp` | `packages/pcp/package.nix` | Re-adds `pcp` removed from nixpkgs |
| `proton-vpn-cli` | `0.1.2` (`refs/heads/stable`) | `fetchFromGitHub` | `github:ProtonVPN/proton-vpn-cli` | `packages/proton-vpn-cli/default.nix` | |
| `reveal-js` | `5.1.0` | `fetchFromGitHub` | `github:hakimel/reveal.js` | `packages/reveal-js.nix` | |
| `spookfox-firefox-extension` | `0.8.1` | `fetchurl` | `github:bitspook/spookfox` (`spookfox-ff.xpi`) | `packages/spookfox-firefox-extension.nix` | |
| `tree-sitter-moonbit` | `unstable-2026-04-07` (`82237f3`) | `fetchFromGitHub` | `github:moonbitlang/tree-sitter-moonbit` | `packages/tree-sitter-moonbit.nix` | |
| Jellyfin Open Subtitles plugin | `24.0.0.0` | `fetchzip` | `https://repo.jellyfin.org/files/plugin/open-subtitles/open-subtitles_24.0.0.0.zip` | `hosts/misfit/configuration.nix` | Inline in `misfit` host config |

### AI / ML / GPU Packages

| Package | Current Pin | Fetcher | Upstream Source | Definition | Notes |
| :--- | :--- | :--- | :--- | :--- | :--- |
| `parakeet-mlx` | `0.5.1` (`ba03a1b`) | `fetchFromGitHub` | `github:senstella/parakeet-mlx` | `packages/parakeet-mlx.nix` | |
| `mlx-speech` | `0-unstable-2026-04-01` (`d7bb3d7`) | `fetchFromGitHub` | `github:appautomaton/mlx-speech` | `packages/mlx-speech.nix` | |
| `mlx` / `mlx_metal` | `0.31.1` | `fetchPypi` | PyPI `mlx`, `mlx-metal` | `packages/flake.nix` | Sub-flake overlay |
| `tensorfold-zig` | `db28187`, `e1f564e`, Zig `0.17.0` | `fetchFromGitHub` / `fetchurl` | `github:ashhart/TensorFold`, `github:MiaAI-Lab/Qwen3.8-Flash-Next-Single-DGX-Spark-TensorFold`, `ziglang.org` | `packages/tensorfold-zig/src.nix` | |
| `tensorfold-inkling2` | `dc2ca8a`, `3c1c460`, `9778737` | `fetchFromGitHub` / `fetchgit` / `fetchurl` | `github:jschmied/TensorFold`, `github:yuanw/Inkling-2-Mini-DGX-Spark-TensorFold`, `github:mlc-ai/xgrammar`, `libjpeg-turbo` `3.1.4.1`, `libwebp` `1.6.0` | `packages/tensorfold-inkling2/src.nix` | |

### Pi Extensions

| Package | Current Pin | Fetcher | Upstream Source | Definition | Notes |
| :--- | :--- | :--- | :--- | :--- | :--- |
| `pi-better` | `0.2.0` (`v0.2.0`) | `fetchFromGitHub` | `github:nicobailon/pi-better` | `packages/pi-extensions/pi-better.nix` | Exposed in `packages/release.nix`, but not listed in `just nix-update` |

### Emacs Packages

| Package | Current Pin | Fetcher | Upstream Source | Definition | Notes |
| :--- | :--- | :--- | :--- | :--- | :--- |
| `ghostel` | `0.66.0` (`v0.66.0`) | `fetchFromGitHub` | `github:dakra/ghostel` | `modules/editor/emacs/ghostel.nix` | Also pins `zigDeps` |
| `rexel` / `consult-rexel` | `0.6.0` (`v0.6.0`) | `fetchFromGitHub` | `github:dakra/rexel` | `modules/editor/emacs/features/rexel.nix` | |
| `ladybird` | `0.1.0-unstable-2026-11-24` (`ca3cbfb`) | `fetchFromGitHub` | `github:dakra/ladybird.el` | `packages/emacs/ladybird.nix` | |
| `magit` | `4.7.1-unstable-2026-10-02` (`e170858`) | `fetchFromGitHub` | `github:magit/magit` | `packages/emacs/magit.nix` | |
| `ecss` | `0.1.0-unstable-2026-10-22` (`bfb553a`) | `fetchFromGitHub` | `github:emacs-taf/ecss` | `packages/emacs/ecss.nix` | ETAF stack |
| `ebox` | `3.1.2-unstable-2026-11-14` (`09f5ab3`) | `fetchFromGitHub` | `github:emacs-taf/ebox` | `packages/emacs/ebox.nix` | ETAF stack |
| `etaf` | `0.3.5-unstable-2026-11-09` (`59bf3c6`) | `fetchFromGitHub` | `github:emacs-taf/etaf` | `packages/emacs/etaf.nix` | ETAF stack |
| `etaf-ui` | `0.3.3-unstable-2026-11-06` (`09af2e0`) | `fetchFromGitHub` | `github:emacs-taf/etaf-ui` | `packages/emacs/etaf-ui.nix` | ETAF stack |
| `agent-shell-knockknock` | `0.0.1-unstable-2026-03-16` (`5673243`) | `fetchFromGitHub` | `github:xenodium/agent-shell-knockknock` | `packages/emacs/agent-shell-knockknock.nix` | In `packages/release.nix`, missing from `just nix-update` |
| `agent-shell-manager` | `0-unstable-2026-03-16` (`53b73f1`) | `fetchFromGitHub` | `github:jethrokuan/agent-shell-manager` | `packages/emacs/agent-shell-manager.nix` | In `packages/release.nix`, missing from `just nix-update` |
| `whisper` | `0.1.5-unstable-2025-01-10` (`fd9bf57`) | `fetchFromGitHub` | `github:natrys/whisper.el` | `packages/emacs/whisper-el.nix` | |
| `emacs-reader` | `0-unstable-2025-07-28` (`9824fc9`) | `fetchFromGitea` | Gitea `MonadicSheep/emacs-reader` | `packages/emacs/emacs-reader.nix` | In `packages/release.nix`, missing from `just nix-update` |
| `emacs-reveal` | `9.52.0` (`a201482`) | `fetchFromGitLab` | GitLab `oer/emacs-reveal` | `packages/emacs/emacs-reveal.nix` | In `packages/release.nix`, missing from `just nix-update` |
| `moonbit-mode` | `0.1.0` (`5b330a9`) | `fetchFromGitHub` | `github:tonyfettes/moonbit-mode` | `packages/emacs/moonbit-mode.nix` | |
| `holo-layer` | `0-unstable-2025-04-05` (`d99a7e2`) | `fetchFromGitHub` | `github:manateelazycat/holo-layer` | `packages/emacs/holo-layer.nix` | |
| `lspce` | `unstable-2024-04-27` (`a5e27ba`) | `fetchFromGitHub` | `github:zbelial/lspce` | `packages/emacs/lspce.nix` | |
| `winpulse` | `0-unstable-2025-02-14` (`7d748b6`) | `fetchFromGitHub` | `github:xenodium/winpulse` | `packages/emacs/winpulse.nix` | |
| `transient-showcase` | `0.0.1` (`814b85e`) | `fetchFromGitHub` | `github:positron-solutions/transient-showcase` | `modules/editor/emacs/packages/transient-showcase.nix` | |

---

## 2. Automated via `just` Recipes

### `just nix-update`

Defined in `justfile` (using `nix-update` against `packages/release.nix`, plus `update-rex` and `update-ladybird`).

#### CLI & Desktop Apps
| Package | Current Pin | Upstream Source | Definition |
| :--- | :--- | :--- | :--- |
| `cursor-agent-acp` | `0.7.1` (`caf3583`) | `github:blowmage/cursor-agent-acp-npm` | `packages/cursor-agent-acp.nix` |
| `pi-acp` | `0.0.35-unstable-2026-11-21` (`41fb17a`) | `github:svkozak/pi-acp` | `packages/pi-acp.nix` |
| `tccutil-manage` | `1.5.5` (`v1.5.5`) | `github:jacobsalmela/tccutil` | `packages/tccutil/default.nix` |
| `rex` | server `1.0.2-snapshot.3025`, app `1.0.1` (`2308`) | `blob.superlogical.com` / `pkgs.superlogical.com` | `packages/rex/package.nix`, `packages/rex/sources.json` (`just update-rex`) |
| `ladybird-bin` | `2026.49.1` | `download.ladybird.org` | `packages/ladybird/package.nix`, `packages/ladybird/sources.json` (`just update-ladybird`) |

#### Pi Extensions
| Package | Current Pin | Upstream Source | Definition |
| :--- | :--- | :--- | :--- |
| `pi-cursor-agent` | `0.4.4` | `github:sudosubin/pi-frontier` | `packages/pi-extensions/pi-cursor-agent/default.nix` |
| `pi-interactive-shell` | `0.18.0` | `github:nicobailon/pi-interactive-shell` | `packages/pi-extensions/pi-interactive-shell.nix` *(vendored lockfile)* |
| `pi-permission-gate` | `0-unstable-2026-09-22` (`798cf28`) | `github:rytswd/pi-agent-extensions` | `packages/pi-extensions/pi-permission-gate.nix` |
| `pi-slow-mode` | `0-unstable-2026-09-22` (`798cf28`) | `github:rytswd/pi-agent-extensions` | `packages/pi-extensions/pi-slow-mode.nix` |
| `pi-ponytail` | `5.3.3-unstable-2026-11-22` (`ebd8654`) | `github:DietrichGebert/ponytail` | `packages/pi-extensions/pi-ponytail.nix` |
| `pi-subagents` | `0.90.0` | `github:nicobailon/pi-subagents` | `packages/pi-extensions/pi-subagents.nix` |
| `pi-antigravity` | `0.16.0-unstable-2026-11-27` (`09c16ae`) | `github:Rahularya01/pi-antigravity` | `packages/pi-extensions/pi-antigravity.nix` *(vendored lockfile)* |

#### Emacs Packages
| Package | Current Pin | Upstream Source | Definition |
| :--- | :--- | :--- | :--- |
| `acp` | `0.20.3-unstable-2026-11-21` (`041470e`) | `github:xenodium/acp.el` | `packages/emacs/acp.nix` |
| `agent-shell` | `0.99.7-unstable-2026-12-05` (`ec27517`) | `github:xenodium/agent-shell` | `packages/emacs/agent-shell.nix` |
| `auto-save` | `0-unstable-2026-01-12` (`515a0f5`) | `github:manateelazycat/auto-save` | `packages/emacs/auto-save.nix` |
| `consult-omni` | `0.1-unstable-2026-06-25` (`3a126ee`) | `github:armindarvish/consult-omni` | `packages/emacs/consult-omni/default.nix` |
| `gptel` | `0.9.9.6-unstable-2026-11-30` (`9fdb902`) | `github:karthink/gptel` | `packages/emacs/gptel.nix` |
| `gptel-agent` | `0-unstable-2026-12-05` (`e5b92d8`) | `github:karthink/gptel-agent` | `packages/emacs/gptel-agent.nix` |
| `gptel-quick` | `0-unstable-2026-06-07` (`36fe296`) | `github:karthink/gptel-quick` | `packages/emacs/gptel-quick.nix` |
| `hel` | `new_undo_system-unstable-2026-11-16` (`68941b0`) | `github:helheim-emacs/hel` | `packages/emacs/hel.nix` |
| `hel-collection` | `0-unstable-2026-08-31` (`7d0d050`) | `github:helheim-emacs/hel-collection` | `packages/emacs/hel-collection.nix` |
| `hel-ghostel` | `0.3.0-unstable-2026-07-09` (`999df8d`) | `github:helheim-emacs/hel-ghostel` | `packages/emacs/hel-ghostel.nix` |
| `hel-leader` | `2.1-unstable-2026-07-09` (`3223007`) | `github:helheim-emacs/hel-leader` | `packages/emacs/hel-leader.nix` |
| `hurl-mode` | `0-unstable-2026-08-23` (`054a9bb`) | `github:JasZhe/hurl-mode` | `packages/emacs/hurl-mode.nix` |
| `knockknock` | `0-unstable-2026-01-07` (`0920b9b`) | `github:konrad1977/knockknock` | `packages/emacs/knockknock.nix` |
| `markdown-table-wrap` | `0.2.0-unstable-2026-08-06` (`f846b77`) | `github:dnouri/markdown-table-wrap` | `packages/emacs/markdown-table-wrap.nix` |
| `md-ts-mode` | `0.5-unstable-2026-10-04` (`769ef52`) | `github:dnouri/md-ts-mode` | `packages/emacs/md-ts-mode.nix` |
| `ob-gptel` | `0-unstable-2026-10-27` (`65646ef`) | `github:jwiegley/ob-gptel` | `packages/emacs/ob-gptel.nix` |
| `ob-racket` | `1.3.0-unstable-2024-05-31` (`c7b7eee`) | `github:hasu/emacs-ob-racket` | `packages/emacs/ob-racket.nix` |
| `pilish` | `3.5.0-unstable-2026-12-02` (`cfb2adb`) | `github:dnouri/pilish` | `packages/emacs/pilish.nix` |
| `shell-maker` | `0.98.5-unstable-2026-11-24` (`6745635`) | `github:xenodium/shell-maker` | `packages/emacs/shell-maker.nix` |
| `spookfox` | `0.8.1-unstable-2026-02-18` (`26819f3`) | `github:bitspook/spookfox` | `packages/emacs/spookfox.nix` |
| `thrift-mode` | `0-unstable-2017-06-12` (`1293a54`) | `github:emacsmirror/thrift-mode` | `packages/emacs/thrift-mode.nix` |
| `ultra-scroll` | `0.7.1-unstable-2026-08-28` (`8aa8e74`) | `github:jdtsmith/ultra-scroll` | `packages/emacs/ultra-scroll.nix` |

### Other `just` Update Commands

- **`just bump-1password`**: updates `_1password-gui` (`8.12.40`, `packages/_1password-gui/sources.json`).
- **`just update-wk`**: updates Workiva sources from `nix-home-private` via `nvfetcher-work-sources` + `bump-semver-git-sources`.
- **`just update-all`** / **`just update <input>`**: updates flake inputs in `flake.nix`.
  - **Note on hardcoded rev pins in `flake.nix`** (not moved by `nix flake update`):
    - `nixpkgs-spark` → `github:NixOS/nixpkgs/58a4d239dccd`
    - `nixified-ai` → `github:nixified-ai/flake/7408b8bca6c0043dee3b583093e8a5b79a7bda89`
    - `mono-nix` → `github:yuanw/mono-gateway-nix/f6560787c95b95af9d0457d3213e6d2e38770892`
