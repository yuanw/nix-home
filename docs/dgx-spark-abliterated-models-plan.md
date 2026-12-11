# DGX Spark Native Abliterated Models Plan

Plan for running abliterated (refusal-removed) LLMs natively on `dgx-spark` (1× NVIDIA GB10, 128 GiB unified LPDDR5X, NixOS + CUDA 13.2) without Docker/Podman.

## 1. Trust & Tooling Assessment

- **`p-e-w/heretic` & maintained forks:**
  - `p-e-w/heretic` was archived in late 2026 after the author's passing.
  - **`Oathbreaker-AI/oathburn`** is the actively maintained Linux/CUDA fork of Heretic, updated for late-2026 architectures (including Qwen4).
  - `sunkencity999/blasphemer` is Apple Silicon/MPS-focused and not targeted at DGX Spark.
- **Pre-abliterated checkpoints (`orcarouter` / derivatives):**
  - `orcarouter` (`orcarouter.ai`) uses Arditi-style directional weight orthogonalization (no fine-tuning) and publishes safetensors/GGUF/MLX releases.
  - **`heswithme/Inkling-2-Mini-Orca-Abliterated-NVFP4`** (`47d07289c9902f99f28e97321437afa7612a85e6`) replays `orcarouter/Inkling-2-Mini-abliterated@3fb8f74df2ee` onto the exact upstream `thinkingmachines/Inkling-2-Mini@7a67ae23` NVFP4/MXFP8 layout used by `modules/inkling2.nix`:
    - `config.json` is byte-for-byte identical to upstream `thinkingmachines/Inkling-2-Mini`.
    - `mtp.safetensors` and untouched weights stay bit-for-bit identical.
    - Ships `ABLITERATION.json`, `SHA256SUMS`, `eval/orca.summary.txt`, and reproducible build scripts under `recipe/`.
    - Exclude `basalt/*` on download (`--exclude "basalt/*"`) to skip the ~19 GiB `.basalt` file that TensorFold does not use.
  - **`Blackfrost-AI/Inkling-2-Mini-Derisked`** (`c352150aacc7d0ca4f6e4f4994cfe39b1077daa8`) is the `RERISKED=1` false-refusal-reduced variant (keeps a safety floor, unlike full abliteration).
- **Verification hygiene for third-party weights:**
  1. Only load `.safetensors` or `.gguf` (never pickle `.bin`).
  2. Diff `config.json`, `tokenizer_config.json`, and any custom `.py` files against the upstream base repo before enabling `--trust-remote-code`.
  3. Pin an immutable git commit SHA (`modelRevision`) in NixOS config.

## 2. Candidate Models vs. Native Runtimes (1× DGX Spark)

| Model | Memory Footprint | Native Engine (No Docker) | Status / Tradeoffs |
| :--- | :--- | :--- | :--- |
| **Inkling-2-Mini** (26.4B MoE / 3.4B active) | ~19–27 GiB (NVFP4/MXFP8) or ~53 GiB (BF16) | **TensorFold** (`modules/inkling2.nix`, already native) or vLLM 0.23+/nightly | **Phase 1 target.** NVFP4 abliterated checkpoint drops straight into `tensorfold-inkling2`. |
| **Qwen4-35B-A3B** (35B MoE / 3B active) | ~20–25 GiB (4-bit) or ~70 GiB (BF16) | vLLM 0.23+/nightly (native) or `llama.cpp` | **Best DIY `oathburn` target** (BF16 fits in 128 GiB). Pre-abliterated checkpoints also exist (`orcarouter`, `huihui-ai`). |
| **GLM-5.3-Flash** | Tight on 1× Spark (MiaAI-Lab EXL3 recipe targets 2× Sparks) | TensorFold EXL3 or `llama.cpp` GGUF | mHC layers resist naive abliteration; use pre-abliterated GGUF/EXL3 (`huihui-ai`, `lovesenko`) rather than DIY Heretic. |

### Why `graham33/nixos-dgx-spark`'s `vllm-nix` Needs an Upgrade for Late-2026 Models

`hosts/clan.nix` pins `nixpkgs-spark` (`58a4d239dccd`), which ships **vLLM 0.16.0** (`python3.13-vllm-0.16.0`). Inkling-2-Mini (looped MoE), Qwen4-35B-A3B (Gated DeltaNet + QSA), and GLM-5.3-Flash all require **vLLM 0.23+ / nightly**.

## 3. Phased Rollout

### Phase 1 — Native TensorFold Abliterated Inkling-2-Mini (Implemented)

- Extend `modules/inkling2.nix` with:
  - `modelDownloadExcludes` (`--exclude` flags for `hf download`, used to skip `basalt/*`).
  - `services.inkling2.abliterated` submodule generating a sibling systemd unit `inkling2-mini-abliterated-tf.service` pinned to `heswithme/Inkling-2-Mini-Orca-Abliterated-NVFP4@47d07289c9902f99f28e97321437afa7612a85e6`.
  - Mutual `conflicts` between `inkling2-mini-tf.service`, `inkling2-mini-abliterated-tf.service`, and `tensorfold-zig.service` so only one model occupies the 128 GiB unified memory at a time.
- Add `inkling2-mini-abliterated-tf.service` to `systemd.services.gpu-clock-cap.before` in `hosts/dgx-spark/configuration.nix` so the 2200 MHz SM clock cap is enforced before startup.
- Switch on `dgx-spark` via:
  ```bash
  sudo systemctl start inkling2-mini-abliterated-tf   # stops stock inkling2-mini-tf
  sudo systemctl start inkling2-mini-tf               # switches back to stock
  ```
- **Speculative drafting check:** DFlash2 (`incoai/Inkling-2-Mini-DFlash2`) was trained on the aligned base model. Measure acceptance rate on edge prompts; if acceptance drops, set `services.inkling2.abliterated.drafter = "dspark"` or `drafts = false`.

### Phase 2 — Native Modern vLLM (0.23+ / Nightly) Without Docker

For serving BF16 `orcarouter/Inkling-2-Mini-abliterated` or `Qwen4-35B-A3B-abliterated` via vLLM without Podman/Docker:

- **Option A (Recommended — fast iteration, native):** Wrap a pinned Python 3.13 `uv` venv (`/var/lib/vllm/venv`) with `pkgs.buildFHSEnv` (or `nix-ld` + the merged CUDA 13.2 `cudaHome` from `modules/inkling2.nix`) installing CUDA 13.2 `vllm` 0.23+/nightly wheels for `aarch64-linux`.
- **Option B (Pure Nix):** Add an overlay bumping `pkgs.vllm`, `vllm-flash-attn`, and `transformers` on Python 3.13 with `cudaCapabilities = [ "12.0" "12.1" ]`. Stop any resident model before building so builds fit within the 40 GiB `nix-daemon` / `user-1000.slice` cgroup cap.
- Wire a `package` option in `modules/vllm.nix` for `backend = "native"`, add `conflicts` with TensorFold units, order after `gpu-clock-cap.service`, and use Spark-safe flags (`--gpu-memory-utilization <= 0.85`, `--safetensors-load-strategy eager`, `--reasoning-parser inkling` / `qwen4`).

### Phase 3 — DIY Local Abliteration (`Oathbreaker-AI/oathburn`)

For zero third-party weight trust (best suited to `Qwen/Qwen4-35B-A3B` or `thinkingmachines/Inkling-2-Mini` BF16):

1. Add a `devShell` (`.#oathburn`) on `aarch64-linux` with Python 3.13, CUDA 13.2 `torch`, `transformers`, `safetensors`, `optuna`, and `Oathbreaker-AI/oathburn`.
2. Stop the resident inference service (`sudo systemctl stop inkling2-mini-tf`) to free the full 128 GiB unified memory.
3. Run `oathburn` against official upstream BF16 weights and save the output to `/var/lib/vllm/models/<model>-abliterated` with a manifest recording the `oathburn` commit, layer range, and KL divergence.
4. Serve directly in BF16 via Phase 2 native vLLM, or quantize to NVFP4/FP8 (`llm-compressor` / ModelOpt) or GGUF (`llama.cpp`).

### Phase 4 — Verification & Operational Hygiene

1. **Behavior & quality:** Verify refusal removal on benign red-team/security prompts, confirm `<think>` reasoning tags and tool calls parse cleanly, and run a coding/reasoning smoke test.
2. **Thermals & memory:** Monitor `nvidia-smi` under sustained prefill to confirm clocks stay capped at 2200 MHz and unified memory stays below ~110 GiB.
3. **Network boundary:** Keep `:8888` restricted to LAN/Tailscale or set `TENSORFOLD_API_KEY` (via agenix `environmentFile`) since abliterated models have no safety refusals.
