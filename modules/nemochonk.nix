# NemoChonk-Nano-95B — served natively on the DGX Spark by MiaAI-Lab's
# bare-metal C++17/CUDA 13 engine (packages/nemochonk-engine).
#
# Defaults to the abliterated Heretic checkpoint
# (synthetic0x/NemoChonk-Nano-95B-A7B-Heretic), which preserves the exact
# upstream Mistral 5 params.json, native MXFP4 routed experts, MXFP8
# dense/shared/DSA scales, Pixtral vision encoder, and 3-token MTP head.
#
# One model at a time on the Spark's 128 GiB unified memory: this unit
# Conflicts with inkling2-mini-tf, inkling2-mini-abliterated-tf, and
# tensorfold-zig so starting nemochonk-engine stops any other resident server.
#
# Two coordinated units:
#   - nemochonk-engine.service: downloads the pinned checkpoint + builds the
#     PCA-256 MTP draft sidecar on first start, then serves over a Unix socket.
#   - nemochonk-http.service: lightweight Python/Tekken v15 OpenAI-compatible
#     multimodal HTTP/SSE frontend bound to nemochonk-engine.service.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib)
    mkIf
    mkOption
    optional
    optionalAttrs
    optionals
    optionalString
    types
    concatStringsSep
    escapeShellArg
    replaceStrings
    ;

  cfg = config.services.nemochonk;
  pkg = cfg.package;
  cudaHome = pkg.cudaHome;

  hfDir = repo: "${cfg.hfCache}/hub/models--${replaceStrings [ "/" ] [ "--" ] repo}";
  modelSnapshotDir = "${hfDir cfg.modelId}/snapshots/${cfg.modelRevision}";
  pcaSidecarPath = "${cfg.stateDir}/nc_pca256-${cfg.modelRevision}.bin";

  engineArgs = [
    "--model-dir"
    modelSnapshotDir
    "--gdp-quant"
    cfg.gdpQuant
    "--trunk-quant"
    cfg.trunkQuant
    "--lm-head-quant"
    cfg.lmHeadQuant
    "--max-seq-len"
    (toString cfg.maxSeqLen)
    "--slots"
    (toString cfg.slots)
    "--mtp"
    (toString cfg.mtpSteps)
    "--serve-socket"
    cfg.socketPath
  ]
  ++ optionals (cfg.maxBatch != null) [
    "--max-batch"
    (toString cfg.maxBatch)
  ]
  ++ optionals (cfg.mtpSteps > 0 && cfg.pcaSidecar) [
    "--pca-sidecar"
    pcaSidecarPath
  ]
  ++ cfg.extraEngineArgs;

  httpArgs = [
    "--socket"
    cfg.socketPath
    "--model-dir"
    modelSnapshotDir
    "--model-name"
    cfg.servedName
    "--host"
    cfg.host
    "--port"
    (toString cfg.port)
    "--workers"
    (toString cfg.httpWorkers)
  ];

  # Only one resident LLM server fits in the DGX Spark's 128 GiB unified pool.
  otherModelServices = [
    "tensorfold-zig.service"
    "inkling2-mini-tf.service"
    "inkling2-mini-abliterated-tf.service"
  ];
in
{
  options.services.nemochonk = {
    enable = mkOption {
      type = types.bool;
      default = false;
      description = "Serve NemoChonk-Nano-95B with MiaAI-Lab's native CUDA 13 nemochonk-engine.";
    };

    package = mkOption {
      type = types.package;
      default = pkgs.nemochonk-engine;
      defaultText = lib.literalExpression "pkgs.nemochonk-engine";
      description = "The nemochonk-engine package providing nemochonk_engine, nemochonk-http, and nemochonk-build-pca-head.";
    };

    host = mkOption {
      type = types.str;
      default = "0.0.0.0";
      description = "Bind address for the OpenAI-compatible HTTP API.";
    };

    port = mkOption {
      type = types.port;
      default = 8888;
      description = "TCP port for the API (shares :8888 with Inkling/TensorFold since only one model runs at a time).";
    };

    openFirewall = mkOption {
      type = types.bool;
      default = false;
      description = "Open the firewall for the API port.";
    };

    autoStart = mkOption {
      type = types.bool;
      default = false;
      description = "Start on boot. Off: one model at a time on the Spark (start with `systemctl start nemochonk-engine`).";
    };

    servedName = mkOption {
      type = types.str;
      default = "NemoChonk-Nano-Heretic";
      description = "Model id exposed in /v1/models and API responses.";
    };

    modelId = mkOption {
      type = types.str;
      default = "synthetic0x/NemoChonk-Nano-95B-A7B-Heretic";
      description = ''
        HuggingFace repo of the checkpoint. Defaults to the subspace-protected
        abliterated Heretic checkpoint (for upstream stock weights, use
        `mistralai/NemoChonk-Nano-95B-A7B-Preview` at revision
        `001e8a39c5a0559a4da5683056bcc5547f0a2a18`).
      '';
    };

    modelRevision = mkOption {
      type = types.str;
      default = "10de1c683c072e9aa50965cd629faad8e1e76a1c";
      description = "Pinned HuggingFace git commit SHA for modelId.";
    };

    gdpQuant = mkOption {
      type = types.enum [
        "bf16"
        "mxfp8"
        "mxfp4"
      ];
      default = "mxfp8";
      description = "Load-time quantization for the 32 GDP layers (mxfp8 recommended on GB10).";
    };

    trunkQuant = mkOption {
      type = types.enum [
        "bf16"
        "mxfp8"
        "mxfp4"
      ];
      default = "mxfp8";
      description = "Load-time quantization for dense trunk weights.";
    };

    lmHeadQuant = mkOption {
      type = types.enum [
        "bf16"
        "mxfp8"
      ];
      default = "mxfp8";
      description = "Load-time quantization for the 262K-vocab LM head.";
    };

    maxSeqLen = mkOption {
      type = types.ints.positive;
      default = 524288;
      description = "Maximum context length per session (512K default, up to 1,048,576).";
    };

    slots = mkOption {
      type = types.ints.positive;
      default = 8;
      description = "Maximum concurrent sequence slots (up to 32).";
    };

    maxBatch = mkOption {
      type = types.nullOr types.ints.positive;
      default = 8192;
      description = "Prefill macro-chunk batch cap (upstream DGX Spark Nano default: 8192).";
    };

    mtpSteps = mkOption {
      type = types.ints.unsigned;
      default = 3;
      description = "Multi-Token Prediction speculative draft steps (0 disables MTP).";
    };

    pcaSidecar = mkOption {
      type = types.bool;
      default = true;
      description = "Build and load the ~66.5 MiB PCA-256 MTP draft LM head sidecar (zero loss in target verification exactness).";
    };

    trackBPrefill = mkOption {
      type = types.bool;
      default = true;
      description = "Enable GB10 Track B prefill (NC_DENSE_PREFILL_MX8=15, NC_MOE_PREFILL_QMMA=1; ~22% faster prefill and ~5.8 GiB lower RAM). Set false for strict bitwise Track A.";
    };

    kvPoolPages = mkOption {
      type = types.nullOr types.ints.positive;
      default = null;
      description = "Optional NC_KV_POOL_PAGES override (256 tokens/page; null uses engine default 16384 = 4.19M pooled tokens / ~23.2 GiB).";
    };

    httpWorkers = mkOption {
      type = types.ints.positive;
      default = 4;
      description = "Number of multiprocess SO_REUSEPORT Python/Tekken tokenizer worker processes (~280 MiB each).";
    };

    defaultReasoningEffort = mkOption {
      type = types.enum [
        "none"
        "low"
        "high"
        "max"
      ];
      default = "high";
      description = "NC_DEFAULT_REASONING_EFFORT when a request omits reasoning_effort.";
    };

    allowRemoteImages = mkOption {
      type = types.bool;
      default = false;
      description = "NC_ALLOW_REMOTE_IMAGES: allow fetching http(s) URLs in image_url (data: URIs always work).";
    };

    extraEngineArgs = mkOption {
      type = types.listOf types.str;
      default = [ ];
      description = "Additional command-line flags passed to nemochonk_engine.";
    };

    extraEngineEnv = mkOption {
      type = types.attrsOf types.str;
      default = { };
      description = "Additional environment variables for nemochonk-engine.service.";
    };

    extraHttpEnv = mkOption {
      type = types.attrsOf types.str;
      default = { };
      description = "Additional environment variables for nemochonk-http.service.";
    };

    socketPath = mkOption {
      type = types.str;
      default = "/run/nemochonk/engine.sock";
      description = "Unix domain socket path between nemochonk-engine and nemochonk-http.";
    };

    engineReadyTimeout = mkOption {
      type = types.ints.positive;
      default = 1800;
      description = "Seconds nemochonk-http waits for the engine socket to appear during cold weight quantization.";
    };

    stateDir = mkOption {
      type = types.path;
      default = "/var/lib/nemochonk";
      description = "State directory storing generated PCA sidecars and engine caches.";
    };

    hfCache = mkOption {
      type = types.path;
      default = "/var/lib/vllm/huggingface";
      description = "Shared HuggingFace cache holding the ~59 GiB checkpoint.";
    };

    environmentFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      description = "Environment file loaded by both units (e.g. agenix HF_TOKEN for download and optional API_KEY / NC_API_KEY).";
    };
  };

  config = mkIf cfg.enable {
    networking.firewall.allowedTCPPorts = mkIf cfg.openFirewall [ cfg.port ];

    systemd.tmpfiles.rules = [
      "d ${cfg.stateDir} 0755 root root - -"
      "d /run/nemochonk 0755 root root - -"
    ];

    systemd.services.nemochonk-engine = {
      description = "NemoChonk-Engine native CUDA 13 daemon (${cfg.servedName})";
      after = [ "network-online.target" ];
      wants = [
        "network-online.target"
        "nemochonk-http.service"
      ];
      wantedBy = optional cfg.autoStart "multi-user.target";
      conflicts = otherModelServices;

      path = [
        pkgs.coreutils
        pkgs.bash
      ];

      environment = {
        HF_HOME = cfg.hfCache;
        HF_HUB_OFFLINE = "1";
        HOME = cfg.stateDir;
        LD_LIBRARY_PATH = "/run/opengl-driver/lib:${cudaHome}/lib64:${cudaHome}/lib";
      }
      // optionalAttrs cfg.trackBPrefill {
        NC_DENSE_PREFILL_MX8 = "15";
        NC_MOE_PREFILL_QMMA = "1";
      }
      // optionalAttrs (cfg.kvPoolPages != null) {
        NC_KV_POOL_PAGES = toString cfg.kvPoolPages;
      }
      // cfg.extraEngineEnv;

      preStart = ''
        set -eu
        rm -f ${escapeShellArg cfg.socketPath}

        snap=${escapeShellArg modelSnapshotDir}
        complete=1
        for f in params.json tekken.json \
          consolidated-00001-of-00004.safetensors \
          consolidated-00002-of-00004.safetensors \
          consolidated-00003-of-00004.safetensors \
          consolidated-00004-of-00004.safetensors; do
          if [ ! -f "$snap/$f" ]; then
            complete=0
            break
          fi
        done

        if [ "$complete" -eq 1 ]; then
          echo "checkpoint present: $snap"
        else
          echo "downloading ${cfg.modelId}@${cfg.modelRevision} (~59 GiB) into ${cfg.hfCache}/hub (resumes if interrupted)"
          HF_HUB_OFFLINE=0 ${pkgs.python313Packages.huggingface-hub}/bin/hf download \
            ${escapeShellArg cfg.modelId} \
            --revision ${escapeShellArg cfg.modelRevision} \
            --cache-dir ${escapeShellArg "${cfg.hfCache}/hub"}
        fi

        for f in params.json tekken.json \
          consolidated-00001-of-00004.safetensors \
          consolidated-00002-of-00004.safetensors \
          consolidated-00003-of-00004.safetensors \
          consolidated-00004-of-00004.safetensors; do
          test -f "$snap/$f"
        done

        ${optionalString (cfg.mtpSteps > 0 && cfg.pcaSidecar) ''
          pca=${escapeShellArg pcaSidecarPath}
          if [ -f "$pca" ]; then
            echo "PCA-256 sidecar present: $pca"
          else
            echo "building PCA-256 MTP draft LM head sidecar: $pca"
            tmp="$pca.tmp.$$"
            rm -f "$tmp"
            ${pkg}/bin/nemochonk-build-pca-head \
              --model-dir "$snap" \
              --out "$tmp" \
              --rank 256
            mv -f "$tmp" "$pca"
          fi
        ''}
      '';

      serviceConfig = {
        Type = "simple";
        WorkingDirectory = cfg.stateDir;
        EnvironmentFile = optional (cfg.environmentFile != null) cfg.environmentFile;
        ExecStart = concatStringsSep " " (
          [ "${pkg}/bin/nemochonk_engine" ] ++ map escapeShellArg engineArgs
        );
        ExecStopPost = "${pkgs.coreutils}/bin/rm -f ${escapeShellArg cfg.socketPath}";
        LimitMEMLOCK = "infinity";
        LimitNOFILE = 65536;
        # First start downloads ~59 GiB + builds PCA sidecar + quantizes weights.
        TimeoutStartSec = 0;
        TimeoutStopSec = 120;
        KillSignal = "SIGINT";
      };
    };

    systemd.services.nemochonk-http = {
      description = "NemoChonk-Engine OpenAI multimodal HTTP server (${cfg.servedName})";
      after = [ "nemochonk-engine.service" ];
      bindsTo = [ "nemochonk-engine.service" ];
      partOf = [ "nemochonk-engine.service" ];
      wantedBy = optional cfg.autoStart "multi-user.target";

      path = [
        pkgs.coreutils
        pkgs.systemd
      ];

      environment = {
        HOME = cfg.stateDir;
        NC_DEFAULT_REASONING_EFFORT = cfg.defaultReasoningEffort;
        NC_ALLOW_LOCAL_IMAGES = "0";
        NC_ALLOW_REMOTE_IMAGES = if cfg.allowRemoteImages then "1" else "0";
      }
      // cfg.extraHttpEnv;

      preStart = ''
        set -eu
        sock=${escapeShellArg cfg.socketPath}
        echo "waiting for nemochonk-engine socket $sock (timeout ${toString cfg.engineReadyTimeout}s)"
        i=0
        while [ "$i" -lt ${toString cfg.engineReadyTimeout} ]; do
          if [ -S "$sock" ]; then
            exit 0
          fi
          if ! systemctl is-active --quiet nemochonk-engine.service; then
            echo "nemochonk-engine.service is no longer active" >&2
            exit 1
          fi
          sleep 1
          i=$((i + 1))
        done
        echo "timed out waiting for $sock" >&2
        exit 1
      '';

      serviceConfig = {
        Type = "simple";
        WorkingDirectory = cfg.stateDir;
        EnvironmentFile = optional (cfg.environmentFile != null) cfg.environmentFile;
        ExecStart = concatStringsSep " " ([ "${pkg}/bin/nemochonk-http" ] ++ map escapeShellArg httpArgs);
        TimeoutStartSec = 0;
        TimeoutStopSec = 30;
        Restart = "on-failure";
        RestartSec = 5;
      };
    };
  };
}
