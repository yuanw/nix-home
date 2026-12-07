# `agent-cat` & `agent-workflows` Playbook

How to run priced workflows day-to-day on `mist` (and other hosts) with `agentic-run`, `wf`, the Brick TUI, and Emacs — and how to extend `~/.config/agent-cat/routing.yaml` with **OpenRouter** and **Cursor (ACP)** alongside the local **DGX Spark** model.

## How the Pieces Fit Together

There are five layers, each doing one job:

1. **Two runners, one CLI (`agentic-run` & `wf`)**
   - `agentic-run` comes from `inputs.agent-cat` and holds 11 canonical language examples (`harden`, `hello`, `capital`, `triage`, `plan-feature`, `review-lite`, `ship-feature-lite`, `grind-tests`, `stack-prs`, `structured`, `structured-result`).
   - `wf` comes from `inputs.agent-workflows` (`bin/Main.hs` is literally `cliMain registry`) and holds 46 practical workflows (`hello-world`, `review-heavy`, `green-ci`, `commit`, `fess`, `stack`, `confer`, `debate`, `issue`, `taskmaster`, `wiggum`, `wiggum-duet`, etc.).
2. **ACP adapter (`pkgs.pi-acp`)**
   - Bridges `agent-cat`'s Agent Client Protocol (line-delimited JSON-RPC 2.0 over stdio) into the configured `pi` binary, inheriting `~/.pi/agent/models.json`, `~/.pi/agent/auth.json`, thinking-effort mapping (`off`..`max`), and file/shell tools (granted by `agent-cat` only to `effect`-annotated `act` nodes).
3. **Version-2 routing (`~/.config/agent-cat/routing.yaml`, mode `0600`)**
   - Generated declaratively by `modules/coding-agents/agent-cat/default.nix` during `just switch` (`home.activation.agentCatRouting`).
   - Maps every symbolic profile (`deep`, `deep-thinker`, `opus`, `fable`, `gpt-5.5-pro`, `gemini-3.1-pro-preview`, `worker`, `partner`, `translate-en*`, etc.) to an engine + exact model + thinking level.
   - Default persona is `dgx-spark` (`dgx-spark/Inkling-2-Mini` at `http://dgx-spark.local:8888/v1`), with `stub` available for zero-cost offline tests.
4. **Emacs client (`modules/editor/emacs/features/wf.nix`)**
   - Puts `inputs.agent-workflows/emacs` on `load-path` and loads `wf-service` (`M-x wf-run`, `wf-plan`, `wf-cost`, `wf-history`, `wf-service`).
5. **Local vs. Service mode**
   - **Local mode (default):** `agentic-run`, `wf`, `--tui`, and Emacs `wf-run` each run workflows directly in the foreground or a local subprocess.
   - **Service mode (optional):** `agentic-run --manager init` + `--manager serve` runs a TLS 1.3 + SQLite daemon on `127.0.0.1:8443/v1` so `--tui --service` and Emacs `M-x wf-service` can share drafts, reviews, runs, and human decisions across clients.

```text
wf / agentic-run (symbolic profile, e.g. `deep-thinker`)
  -> ~/.config/agent-cat/routing.yaml (persona -> engine -> exact model + thinking)
    -> ACP adapter (pi-acp | cursor-agent-acp | claude-agent-acp | codex-acp | stub)
      -> Model backend (DGX Spark Inkling-2-Mini | OpenRouter | Cursor | Anthropic/OpenAI)
```

> **Note on `ext-pi` (Pi extension):** `modules.agent-cat.piExtension.enable` defaults to `false`. `agent-cat/ext-pi/src/pi-remote-runtime.mjs` imports `@earendil-works/pi-client` and `@earendil-works/chord` at module load time, which exist only in `agent-cat`'s 1.0.1 Pi fork and crash upstream Pi 1.7.x (and `pi-acp`) at startup. Leave it `false` while tracking `github:earendil-works/pi` main.

---

## Playbook 1: Daily Usage (`agentic-run` & `wf`)

### Step 1 — Inspect available workflows and pre-spend prices (free, offline)

`list`, `help`, `plan`, and `cost` spend zero tokens and spawn no adapter:

```bash
# List all registered workflows
agentic-run list
wf list

# Read a workflow's inputs, transport guidance, and example invocations
wf help hello-world
wf help review-heavy
agentic-run help harden

# Static pre-spend contract: level, node count, path count, min/max questions
wf plan review-heavy
wf cost wiggum-duet
agentic-run cost harden
```

### Step 2 — Check active routing and rehearse offline

```bash
# Verify ~/.config/agent-cat/routing.yaml parses and see resolved profiles
agentic-run --routing --offline
wf --routing --persona stub --offline

# Rehearse any workflow with canned replies (no network, no shell commands)
agentic-run run harden --scripted
wf run hello-world --scripted --input-arg language=Spanish
wf run review-heavy --scripted --input-arg scope= --input-arg paths=
```

### Step 3 — Run live against the local DGX Spark model

**Routing-only mode** (recommended for fully pinned workflows — uses `default-persona: dgx-spark` from `routing.yaml` automatically):

```bash
# Runs on dgx-spark/Inkling-2-Mini via pi-acp with zero backend flags
wf run hello-world --input-arg language=Spanish

# Switch persona for one invocation (precedence: --persona > AGENT_CAT_PERSONA > project > user default)
wf run hello-world --persona stub --input-arg language=Spanish
```

**Explicit ACP target** (required for workflows that have unpinned model asks, tool asks, or person asks — such as `agentic-run`'s `hello`, `capital`, or `harden`):

```bash
# Discover every model and effort value advertised by pi-acp
agentic-run adapter-options --adapter "$(command -v pi-acp)"

# Run with explicit adapter, model, and thinking effort
agentic-run run capital \
  --engine acp \
  --adapter "$(command -v pi-acp)" \
  --model dgx-spark/Inkling-2-Mini \
  --effort low

# Same pattern for wf rows that include tool/person steps (e.g. git/linter receipts)
wf run confer \
  --engine acp \
  --adapter "$(command -v pi-acp)" \
  --model dgx-spark/Inkling-2-Mini \
  --effort high \
  --require-pinned \
  --input-arg decision='Split routing into per-host personas' \
  --input-arg context='mist uses DGX Spark; wk01174 uses Cursor and Claude'
```

> **Tip:** Pass `--input-file NAME=PATH` instead of `--input-arg NAME=VALUE` whenever an input is multiline or large (diffs, PRDs, transcripts). Always run `wf` from the target repository's directory so `running` evidence commands (`git diff`, `hlint`, `ruff`, etc.) inspect the right tree.

### Step 4 — Terminal UI (`--tui`) and Emacs (`wf.el`)

**Brick TUI** (works for both binaries):

```bash
wf --tui
agentic-run --tui
```

Key flow: `Enter` on a workflow -> type inputs (`Ctrl-D` accepts each) -> select target -> inspect exact review (bounds, paths, effects, profile chains) -> `y`/`Enter` to start -> `r` for verified result, `s` to save mode-0600, `?` for keys.

**Emacs (local mode):**

- `M-x wf-run` — pick a workflow, fill inputs in a native widget form (Literal, Multiline, File, Buffer, Region), review the prepared plan, confirm to run.
- `M-x wf-plan`, `M-x wf-cost`, `M-x wf-help` — read-only inspection.
- `M-x wf-runs` / `M-x wf-history` — reopen live buffers or inspect persistent history (`R` restart, `S` resume, `F` fork, `r` verified result).
- To inspect/run `agentic-run`'s examples instead of `wf`: `(setq wf-program "agentic-run")`.

### Step 5 — Optional Workflow Manager (Service Mode)

Start a background-capable manager so TUI and Emacs share requests, approvals, and runs:

```bash
# 1. One-time init (generates loopback TLS cert, bearer credential, and client/profile.json)
agentic-run --manager init --root "$HOME/agent-cat-manager"

# 2. Run the manager in a terminal or tmux/rex pane
"$HOME/agent-cat-manager/bin/agentic-run" --manager serve \
  --config "$HOME/agent-cat-manager/serve.json"

# 3. Connect TUI to the manager
agentic-run --tui --service "$HOME/agent-cat-manager/client/profile.json"

# 4. Connect Emacs to the manager (in *scratch* or your config)
# (setq wf-manager-profiles (list (expand-file-name "~/agent-cat-manager/client/profile.json")))
# M-x wf-service  ->  M-x wf-run / wf-requests / wf-runs / wf-history

# 5. Graceful shutdown when done
printf '%s' '{"version": 1, "operation": "shutdown"}' \
  | "$HOME/agent-cat-manager/bin/agentic-run" --manager admin \
      --config "$HOME/agent-cat-manager/serve.json"
```

---

## Playbook 2: Extending with OpenRouter (via `pi-acp`)

Because `pi-acp` drives `pi`, **OpenRouter is already built into the adapter you have installed**. You do not need another ACP binary.

### Step 1 — Verify the exact `openrouter/*` model IDs `pi-acp` advertises

`agent-cat` preflight refuses any model ID that does not match `pi-acp`'s advertised list verbatim. Inspect the live list first:

```bash
agentic-run adapter-options --adapter "$(command -v pi-acp)" \
  | tr ',' '\n' \
  | sed 's/^ *//' \
  | grep '^openrouter/' \
  | grep -E 'anthropic|openai|google|deepseek|qwen|auto'
```

Examples verified on `mist` with `pi 1.7.0` + `pi-acp 0.0.35`:

- `openrouter/anthropic/claude-opus-5`
- `openrouter/anthropic/claude-sonnet-5`
- `openrouter/anthropic/claude-fable-5.2`
- `openrouter/openai/gpt-5.5-pro`
- `openrouter/google/gemini-3.1-pro-preview`
- `openrouter/deepseek/deepseek-v4.1-flash`
- `openrouter/qwen/qwen3.8-max-prime`
- `openrouter/openrouter/auto`

### Step 2 — Provide your OpenRouter credential (two options)

- **Option A — `agent-cat` v2 `secrets:` (recommended for explicit preflight checks):**
  Export `OPENROUTER_API_KEY` in your shell (or load it from agenix / 1Password into the shell environment). `routing.yaml` stores only the env-var *name*, never the secret value, and `--routing` reports `credentialReady: false` if the variable is unset.
- **Option B — Pi login (`~/.pi/agent/auth.json`):**
  Run `pi`, execute `/login`, and select OpenRouter. Then omit `extraSecrets` and the engine's `environment` block so `pi-acp` reads `~/.pi/agent/auth.json` directly.

### Step 3 — Add an `openrouter` (and optional `hybrid`) persona in `hosts/<host>.nix`

`modules.agent-cat` provides `extraSecrets`, `extraEngines`, `extraModels`, and `extraPersonas`, which merge cleanly into the generated version-2 `~/.config/agent-cat/routing.yaml` while keeping `dgx-spark` and `stub` intact.

> **Important rule:** Every profile chain used by `agent-workflows` (`opus`, `fable`, `gpt-5.5-pro`, `gemini-3.1-pro-preview`) must stay **single-rung** (length 1). `agent-workflows/src/Workflows/Parties.hs` already attaches authored `fallingBackTo` ladders, and `agent-cat` refuses an authored fallback chain combined with a multi-rung YAML chain.

Add this to `hosts/mist.nix` under `modules.agent-cat`:

```nix
agent-cat =
  let
    rung = model: thinking: {
      chain = [
        {
          inherit model thinking;
          max-output = "unconstrained";
        }
      ];
    };
  in
  {
    enable = true;

    # Omit extraSecrets + engine.environment if you authenticate via `pi` `/login`.
    extraSecrets.openrouter.env = "OPENROUTER_API_KEY";

    extraEngines.openrouter = {
      backend = "acp:${pkgs.pi-acp}/bin/pi-acp";
      provider = "openrouter";
      environment.OPENROUTER_API_KEY.secret = "openrouter";
    };

    extraModels = {
      or-opus = {
        engine = "openrouter";
        select = [ { exact = "openrouter/anthropic/claude-opus-5"; } ];
      };
      or-sonnet = {
        engine = "openrouter";
        select = [ { exact = "openrouter/anthropic/claude-sonnet-5"; } ];
      };
      or-fable = {
        engine = "openrouter";
        select = [ { exact = "openrouter/anthropic/claude-fable-5.2"; } ];
      };
      or-gpt5-pro = {
        engine = "openrouter";
        select = [ { exact = "openrouter/openai/gpt-5.5-pro"; } ];
      };
      or-gemini = {
        engine = "openrouter";
        select = [ { exact = "openrouter/google/gemini-3.1-pro-preview"; } ];
      };
    };

    extraPersonas = {
      # Multi-model OpenRouter persona: each symbolic role hits its intended frontier model.
      openrouter = {
        engines = [ "openrouter" ];
        models = [
          "or-opus"
          "or-sonnet"
          "or-fable"
          "or-gpt5-pro"
          "or-gemini"
        ];
        profiles = {
          deep = rung "or-opus" "high";
          balanced = rung "or-sonnet" "medium";
          review = rung "or-opus" "high";
          reasoning = rung "or-opus" "high";
          coding = rung "or-sonnet" "medium";
          deep-thinker = rung "or-opus" "high";
          opus = rung "or-opus" "high";
          fable = rung "or-fable" "medium";
          "gpt-5.5-pro" = rung "or-gpt5-pro" "high";
          "gemini-3.1-pro-preview" = rung "or-gemini" "high";
          worker = rung "or-sonnet" "medium";
          partner = rung "or-opus" "high";
          translate-en = rung "or-opus" "high";
          translate-en-back = rung "or-sonnet" "high";
          translate-en-verify = rung "or-gemini" "high";
        };
      };

      # Hybrid persona: free local DGX Spark for draft/worker/broad passes,
      # OpenRouter frontier models for synthesis, judging, and lateral review.
      hybrid = {
        engines = [
          "dgx-spark"
          "openrouter"
        ];
        models = [
          "dgx-spark-local"
          "or-opus"
          "or-gemini"
        ];
        profiles = {
          deep = rung "or-opus" "high";
          balanced = rung "dgx-spark-local" "medium";
          review = rung "or-opus" "high";
          reasoning = rung "or-opus" "high";
          coding = rung "dgx-spark-local" "medium";
          deep-thinker = rung "or-opus" "high";
          opus = rung "or-opus" "high";
          fable = rung "dgx-spark-local" "medium";
          "gpt-5.5-pro" = rung "or-opus" "high";
          "gemini-3.1-pro-preview" = rung "or-gemini" "high";
          worker = rung "dgx-spark-local" "medium";
          partner = rung "or-opus" "high";
          translate-en = rung "or-opus" "high";
          translate-en-back = rung "dgx-spark-local" "high";
          translate-en-verify = rung "or-gemini" "high";
        };
      };
    };
  };
```

### Step 4 — Switch and verify OpenRouter

```bash
just switch

# Verify schema & credential readiness offline
agentic-run --routing --persona openrouter --offline
agentic-run --routing --persona hybrid --offline

# Run a workflow on OpenRouter (or hybrid)
wf run hello-world --persona openrouter --input-arg language=Japanese

# One-off model override within an authorized persona (no YAML edit needed)
wf run hello-world --persona openrouter --realize deep-thinker=or-sonnet --input-arg language=Japanese
```

---

## Playbook 3: Extending with Cursor (ACP)

There are **two ways** to drive Cursor from `agent-cat` / `agent-workflows`, and `nix-home` already packages the pieces for both (`packages/pi-extensions/pi-cursor-agent` and `packages/cursor-agent-acp.nix`).

| Path | Adapter | Auth | v2 `routing.yaml` preflight | When to choose |
|---|---|---|---|---|
| **Path A (Recommended)** | `pkgs.pi-acp` + `pi-cursor-agent` extension | `cursor-agent login` / Pi `cursor-agent` provider | Guaranteed (`pi-acp` always advertises `model` + `thought_level` `off`..`max`) | Hosts with `modules.pi.enable = true` (already wired on `wk01174.nix`) |
| **Path B (Standalone)** | `pkgs.cursor-agent-acp` (`blowmage/cursor-agent-acp-npm`) | `cursor-agent login` | Depends on whether `cursor-agent-acp` advertises both `model` and `thought_level`/`effort` (check with `adapter-options`) | Hosts without Pi, or ad-hoc `--engine acp --adapter cursor-agent-acp` runs |

### Path A (Recommended): Cursor through `pi-acp` + `pi-cursor-agent`

1. Enable Cursor CLI and Pi's `cursor-agent` extension in `hosts/<host>.nix` (already done on `hosts/wk01174.nix`):

```nix
modules = {
  cursor.enable = true;
  pi = {
    enable = true;
    extensions.cursor-agent.enable = true;
  };
};
```

2. Authenticate Cursor CLI once (`cursor-agent login`), run `just switch`, and inspect the exact `cursor-agent/*` model IDs `pi-acp` advertises:

```bash
agentic-run adapter-options --adapter "$(command -v pi-acp)" \
  | tr ',' '\n' \
  | sed 's/^ *//' \
  | grep '^cursor-agent/'
```

3. Add a `cursor` engine, model alias(es), and persona to `modules.agent-cat` in `hosts/<host>.nix` (replace `<model-id>` with an exact ID printed above, e.g. `cursor-agent/default` or `cursor-agent/claude-4.5-sonnet`):

```nix
agent-cat =
  let
    rung = model: thinking: {
      chain = [
        {
          inherit model thinking;
          max-output = "unconstrained";
        }
      ];
    };
  in
  {
    enable = true;

    extraEngines.cursor = {
      backend = "acp:${pkgs.pi-acp}/bin/pi-acp";
      provider = "cursor";
    };

    extraModels.cursor-default = {
      engine = "cursor";
      select = [ { exact = "cursor-agent/<model-id>"; } ];
    };

    extraPersonas.cursor = {
      engines = [ "cursor" ];
      models = [ "cursor-default" ];
      profiles = {
        deep = rung "cursor-default" "high";
        balanced = rung "cursor-default" "medium";
        review = rung "cursor-default" "high";
        reasoning = rung "cursor-default" "high";
        coding = rung "cursor-default" "medium";
        deep-thinker = rung "cursor-default" "high";
        opus = rung "cursor-default" "high";
        fable = rung "cursor-default" "medium";
        "gpt-5.5-pro" = rung "cursor-default" "high";
        "gemini-3.1-pro-preview" = rung "cursor-default" "high";
        worker = rung "cursor-default" "medium";
        partner = rung "cursor-default" "high";
        translate-en = rung "cursor-default" "high";
        translate-en-back = rung "cursor-default" "high";
        translate-en-verify = rung "cursor-default" "high";
      };
    };
  };
```

4. Switch and verify:

```bash
just switch
wf --routing --persona cursor --offline
wf run hello-world --persona cursor --input-arg language=Spanish
```

### Path B: Standalone `pkgs.cursor-agent-acp`

If you want `agent-cat` to spawn `cursor-agent-acp` directly without going through `pi`:

1. Enable `modules.cursor.enable = true;` (installs `cursor-agent`) and add `pkgs.cursor-agent-acp` to `modules.agent-cat.extraPackages`:

```nix
modules = {
  cursor.enable = true;
  agent-cat = {
    enable = true;
    extraPackages = [ pkgs.cursor-agent-acp ];
  };
};
```

2. Run `just switch`, authenticate `cursor-agent login`, and probe its ACP options:

```bash
agentic-run adapter-options --adapter "$(command -v cursor-agent-acp)"
```

3. **Ad-hoc run (always works as long as `cursor-agent-acp` speaks ACP v1 `initialize` / `session/new` / `session/prompt`):**

```bash
agentic-run run capital \
  --engine acp \
  --adapter "$(command -v cursor-agent-acp)"

wf run hello-world \
  --engine acp \
  --adapter "$(command -v cursor-agent-acp)" \
  --input-arg language=Spanish
```

4. **Wiring into `routing.yaml` (only if `adapter-options` prints both `model` and `effort`):**

`Agentic.Acp.desiredConfiguration` requires every v2-routed ACP adapter to advertise both a `model` option and a `thought_level`/`effort` option in `session/new`'s `configOptions`. If `adapter-options` prints both, add an engine using `backend = "acp:${pkgs.cursor-agent-acp}/bin/cursor-agent-acp"` and the exact advertised model ID. If `cursor-agent-acp` omits `thought_level`/`effort`, use **Path A** (`pi-acp` + `pi-cursor-agent`) for `routing.yaml` personas and reserve standalone `cursor-agent-acp` for `--engine acp --adapter` runs.

---

## Playbook 4: Per-Project Overrides, Two-Pane `wiggum-duet` & Troubleshooting

### Per-project persona selection (`.agent-cat/routing.yaml`)

Any git repository can choose a persona or reorder already-authorized models by adding `.agent-cat/routing.yaml` at the repo root. Because v2 routing enforces asymmetric trust, a project file **cannot** declare secrets, engines, or endpoints — only `persona` and `profiles` referencing aliases already in that persona's allowlist:

```yaml
version: 2
persona: hybrid
```

Precedence: `--persona NAME` > `AGENT_CAT_PERSONA` > nearest `.agent-cat/routing.yaml` > user `default-persona` (`dgx-spark`).

### Two-pane `wiggum-duet` (worker in one pane, independent judge in another)

`wiggum-duet` uses the runner-supplied `run.routes` fact to refuse before spending anything if `partner` shares a backend with `worker` or the default:

```bash
# Start two agent-deck sessions (e.g. one worker, one partner judge)
agent-deck launch ~/workspaces/my-repo -c codex
agent-deck launch ~/workspaces/my-repo -c claude
agent-deck list

# Run wiggum-duet across both panes
wf run wiggum-duet \
  --session "$PANE_W" \
  --route "partner=deck:$PANE_R" \
  --poll 250 \
  --require-pinned \
  --input-arg goal='Close the two token-refresh races and add regression tests.' \
  --input-arg base=main \
  --input-arg observations= \
  --input-arg parity=
```

---

## Playbook 5: Running `pstack-wf` (`interrogate`, `no-comments`, `bug-fix`)

`pstack-wf` (`packages/pstack-wf`) compiles selected `cursor/plugins/pstack` skills and playbooks into statically priced `agent-cat` workflows using the same `Agentic.Cli.cliMain` runner, `--tui`, Emacs `wf.el` (`(setq wf-program "pstack-wf")`), and version-2 `routing.yaml` profile names (`opus`, `fable`, `gemini-3.1-pro-preview`, `gpt-5.5-pro`).

| Row | Shape | What it enforces |
|---|---|---|
| `interrogate` | `pipeline` (10 asks, 1 path) | Frozen `git` receipts (`--no-ext-diff`) -> intent framing -> 3-seat read-only `panelText` (`fable` / `opus` / `gemini`) -> `act` command verifier -> unslopped synthesis |
| `no-comments` | `branch` (5–11 asks, 6 paths) | Comment Sicko -> independent inspector (`atMost 1` retry; stops cleanly on 2nd rejection) -> `/architect` sketch -> `act` fix -> `confirm (person "owner")` gate for constraint encodings |
| `bug-fix` | `branch` (6–12 asks, 4 paths) | Baseline `repro` receipt (`drawing 0`) -> root-cause diagnosis & critique (`atMost 1`) -> `/architect` sketch -> `act` implementer -> post-fix `repro` receipt (`drawing 1`) + `git diff` -> verbatim before/after reply |

### Inspect & rehearse offline (free)

```bash
pstack-wf list
pstack-wf cost interrogate
pstack-wf plan no-comments --require-pinned

# Rehearse any row with canned replies
pstack-wf run interrogate --scripted --input-arg scope= --input-arg intent=
pstack-wf run no-comments --scripted --input-arg scope=
pstack-wf run bug-fix --scripted --input-arg symptom='scroll drifts' --input-arg repro='npm test' --input-arg scope=
```

### Run live against a repository

> **Important:** Always pass `--scratch "$PWD"` for `--engine acp` runs of git-based workflows. Without `--scratch`, `agent-cat` defaults `cwd` to a fresh temporary directory and `git` receipts abort with exit code 3. Give `act` turns a generous `--timeout` (e.g. `600000` ms) when verification commands run builds or test suites.

```bash
# Adversarial review on a diff range (local DGX Spark via pi-acp)
pstack-wf run interrogate \
  --engine acp \
  --adapter "$(command -v pi-acp)" \
  --model dgx-spark/Inkling-2-Mini \
  --effort medium \
  --scratch "$PWD" \
  --timeout 600000 \
  --input-arg scope='main..HEAD' \
  --input-arg intent=

# Pre-review comment & workaround cleanup
pstack-wf run no-comments \
  --engine acp \
  --adapter "$(command -v pi-acp)" \
  --model dgx-spark/Inkling-2-Mini \
  --effort high \
  --scratch "$PWD" \
  --timeout 600000 \
  --input-arg scope=

# Scientific bug fix with verbatim before/after repro receipts
pstack-wf run bug-fix \
  --engine acp \
  --adapter "$(command -v pi-acp)" \
  --model dgx-spark/Inkling-2-Mini \
  --effort high \
  --scratch "$PWD" \
  --timeout 600000 \
  --input-arg symptom='scroll drifts every 750ms when idle' \
  --input-arg repro='npm test -- scroll' \
  --input-arg scope='src/scroll.ts'
```

### Troubleshooting Quick Reference

| Symptom | Cause | Fix |
|---|---|---|
| `git exited 128 ... not a git repository` | `--engine acp` defaults `cwd` to a fresh `/tmp` scratch directory. | Pass `--scratch "$PWD"` when running git-based workflows (`pstack-wf`, `wf`). |
| `wf: transport: ACP session/new failed: ... stream was destroyed` | `pi` failed to boot inside `pi-acp` (for example an incompatible Pi extension). | Test `pi --print "hi"` directly to see the Node error; keep `modules.agent-cat.piExtension.enable = false` on Pi 1.7.x. |
| `warning: model alias 'dgx-spark-local' is static-unverified` | Normal for `exact:` selectors with no loopback `catalogue:` URL. | Informational only — ACP preflight verifies the model against `pi-acp` before any prompt. |
| `refusal: authored fallback chain combined with multi-rung YAML chain` | A `routing.yaml` profile for `opus`/`fable`/`gpt-5.5-pro`/`gemini-3.1-pro-preview` has 2+ rungs. | Keep each profile's `chain:` to a single rung; let `Workflows.Parties` own fallback order. |
| `refusal: model '...' is not advertised by this adapter` | Model ID typo or provider not registered in Pi. | Run `agentic-run adapter-options --adapter "$(command -v pi-acp)"` and copy the exact string. |
| `refusal: unpinned model question` (or exit 1 without `--engine`) | Routing-only runs require every ask to have a `servedBy` pin and no engine-bound tool/person asks. | Pass `--engine acp --adapter "$(command -v pi-acp)" --model dgx-spark/Inkling-2-Mini --effort high` (or `--scripted` to rehearse). |
| DGX Spark connection refused / timeout | `inkling2-mini-tf.service` stopped or `dgx-spark.local` unreachable. | Verify `curl -sS http://dgx-spark.local:8888/v1/models` and check `ssh yuanw@dgx-spark.local systemctl status inkling2-mini-tf`. |
