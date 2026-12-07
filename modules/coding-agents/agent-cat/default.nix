# Declarative surface for agent-cat: the agent-cat Pi workflow engine, the wf
# toolbox binary, pi-acp, version-2 routing.yaml for the local DGX Spark model,
# and the ext-pi Pi extension.
#
# Configuration is environment variables and one routing file. Neither touches
# manager state: `wf --manager init` creates its own root,
# certificate and client profile, so no part of this module generates a
# credential or starts a manager service.
{
  config,
  lib,
  inputs,
  pkgs,
  ...
}:
let
  cfg = config.modules.agent-cat;
  system = pkgs.stdenv.hostPlatform.system;
  user = config.my.username;
  home = config.my.homeDirectory;
  piEnabled = config.modules.pi.enable or false;

  # wf is a Haskell package built by the Haskell machinery of its own flake,
  # so its lib/links carries the shared libraries of that other nixpkgs. A
  # second Haskell package in the same home.packages list makes buildEnv stop
  # on the conflicting subpath, and only bin of wf belongs on PATH, so it is
  # linked through on its own.
  wf = pkgs.buildEnv {
    name = "wf";
    paths = [ cfg.wfPackage ];
    pathsToLink = [
      "/bin"
    ];
  };

  # ext-pi is the Pi client that ships inside the agent-cat input: a
  # package.json with a pi manifest and a tree of .ts and .mjs files. Every
  # import it makes is one the Pi host supplies, so the tree carries no
  # dependencies and its source is the package. pi-flake normalises that into
  # a loadable Pi package, which is why no wrapper derivation lives here.
  extPi = inputs.pi-flake.lib.${system}.mkPiExtension {
    inherit pkgs;
    pname = "agent-cat-ext-pi";
    src = "${inputs.agent-cat.outPath}/ext-pi";
    runtimePackages = [ pkgs.nodejs ];
  };

  # Default to the local DGX Spark model configured in modules.pi when Pi is
  # pointed at dgx-spark, falling back to Inkling-2-Mini.
  piProvider = config.modules.pi.defaultProvider or null;
  piModel = config.modules.pi.defaultModel or null;
  inferredDgxModel =
    if piProvider == "dgx-spark" && piModel != null then
      "${piProvider}/${piModel}"
    else
      "dgx-spark/Inkling-2-Mini";

  # Single-rung profile chains are deliberate: agent-workflows' Parties.hs
  # attaches authored `fallingBackTo` ladders (reasoning/broad/lateral) to
  # opus/fable/gpt-5.5-pro/gemini-3.1-pro-preview, and agent-cat refuses an
  # authored fallback chain combined with a multi-rung YAML chain.
  #
  # max-output is `unconstrained` because pi-acp advertises `model` and
  # `thought_level` (off..max) without a `max-output` config option.
  mkProfileSet =
    modelAlias:
    let
      rung = thinking: {
        chain = [
          {
            model = modelAlias;
            inherit thinking;
            max-output = "unconstrained";
          }
        ];
      };
    in
    {
      # agent-cat bundled examples (Harden.hs, Isaac.hs, model-definitions.example.yaml)
      deep = rung "high";
      balanced = rung "medium";
      review = rung "high";
      reasoning = rung "high";
      coding = rung "medium";

      # agent-workflows symbolic profiles (HelloWorld.hs, Parties.hs, Translate.hs)
      deep-thinker = rung "high";
      opus = rung "high";
      fable = rung "medium";
      "gpt-5.5-pro" = rung "high";
      "gemini-3.1-pro-preview" = rung "high";
      worker = rung "medium";
      partner = rung "high";
      translate-en = rung "high";
      translate-en-back = rung "high";
      translate-en-verify = rung "high";
    };

  defaultRoutingData = {
    version = 2;
    default-persona = cfg.defaultPersona;

    engines = {
      dgx-spark = {
        backend = "acp:${lib.getExe cfg.acpAdapter}";
        provider = "dgx-spark";
      };
      stub = {
        backend = "acp:stub";
        provider = "agent-cat";
      };
    }
    // cfg.extraEngines;

    models = {
      dgx-spark-local = {
        engine = "dgx-spark";
        select = [
          { exact = cfg.dgxSparkModel; }
        ];
      };
      stub-default = {
        engine = "stub";
        select = [
          { exact = "stub-default"; }
        ];
      };
    }
    // cfg.extraModels;

    personas = {
      dgx-spark = {
        engines = [ "dgx-spark" ];
        models = [ "dgx-spark-local" ];
        profiles = mkProfileSet "dgx-spark-local";
      };
      stub = {
        engines = [ "stub" ];
        models = [ "stub-default" ];
        profiles = mkProfileSet "stub-default";
      };
    }
    // cfg.extraPersonas;
  }
  // lib.optionalAttrs (cfg.extraSecrets != { }) {
    secrets = cfg.extraSecrets;
  };

  yamlFormat = pkgs.formats.yaml { };

  routingStoreFile =
    if cfg.routing != null then
      pkgs.writeText "agent-cat-routing.yaml" cfg.routing
    else if cfg.localModel then
      yamlFormat.generate "agent-cat-routing.yaml" defaultRoutingData
    else
      null;
in
{
  options.modules.agent-cat = {
    enable = lib.mkEnableOption ''
      agent-cat and agent-workflows (wf) on PATH, with version-2
      routing targeting the local DGX Spark model via pi-acp.

      Nothing here starts a service. The Pi extension is enabled through
      modules.pi.extensions.agent-cat, which this module sets.
    '';

    runner = lib.mkOption {
      type = lib.types.package;
      default = inputs.self.packages.${system}.agent-cat;
      description = ''
        The derivation that agent-cat comes from. This is the direct
        agent-cat input, not the revision that agent-workflows pins inside wf
        for the library it links.
      '';
    };

    wfPackage = lib.mkOption {
      type = lib.types.package;
      default = inputs.self.packages.${system}.agent-workflows;
      description = "wf and wf-taskmaster-stage.";
    };

    pstackWfPackage = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = inputs.self.packages.${system}.pstack-wf;
      description = ''
        pstack-wf binary compiling selected cursor/plugins/pstack skills and
        playbooks (interrogate, no-comments, bug-fix) into typed agent-cat 0.2
        workflows. Set to null to omit from PATH.
      '';
    };

    acpBridgePackage = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = inputs.self.packages.${system}.agent-cat-acp;
      description = ''
        agent-cat-acp bridge driving agent-cat 0.2 engines (agent-cat, pstack-wf)
        against an ACP stdio server such as `agy acp`. Set to null to omit from PATH.
      '';
    };

    acpModels = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = {
        deep = "gemini-4-neon";
        balanced = "gemini-4-carbon";
        opus = "claude-opus-5-5";
        fable = "claude-sonnet-5-5";
        "gemini-3.1-pro-preview" = "gemini-4-neon";
        "gpt-5.5-pro" = "gemini-4-hydrogen";
      };
      description = ''
        Symbolic workflow model map written to ~/.config/agent-cat/acp-models.json
        for agent-cat-acp (maps workflow model names like opus/fable/deep to ACP
        model IDs advertised by `agy acp`). Set to `{ }` to skip writing the file.
      '';
    };

    acpAdapter = lib.mkOption {
      type = lib.types.package;
      default = pkgs.pi-acp;
      description = ''
        ACP adapter used by the generated dgx-spark routing engine.
        pi-acp drives the configured Pi installation, inheriting
        ~/.pi/agent/models.json (dgx-spark/Inkling-2-Mini), reasoning-effort
        mapping, and tool execution.
      '';
    };

    localModel = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Generate ~/.config/agent-cat/routing.yaml (version 2) routing all
        agent-cat and agent-workflows symbolic profiles to the local DGX Spark
        model via acpAdapter, with a stub persona for offline rehearsals.
      '';
    };

    dgxSparkModel = lib.mkOption {
      type = lib.types.str;
      default = inferredDgxModel;
      example = "dgx-spark/Inkling-2-Mini";
      description = ''
        Exact model identifier advertised by acpAdapter for the local DGX Spark
        endpoint. Verify with `wf adapter-options --adapter pi-acp`.
      '';
    };

    defaultPersona = lib.mkOption {
      type = lib.types.str;
      default = "dgx-spark";
      description = "Default version-2 routing persona when localModel is enabled.";
    };

    extraSecrets = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf lib.types.anything);
      default = { };
      example = lib.literalExpression ''
        {
          openrouter.env = "OPENROUTER_API_KEY";
        }
      '';
      description = ''
        Additional top-level `secrets` entries merged into the generated
        version-2 routing.yaml (environment-variable references only; never raw
        secret values).
      '';
    };

    extraEngines = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf lib.types.anything);
      default = { };
      description = ''
        Additional `engines` entries merged into the generated version-2
        routing.yaml (for example OpenRouter via pi-acp or Cursor via
        cursor-agent-acp).
      '';
    };

    extraModels = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf lib.types.anything);
      default = { };
      description = ''
        Additional `models` entries merged into the generated version-2
        routing.yaml.
      '';
    };

    extraPersonas = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf lib.types.anything);
      default = { };
      description = ''
        Additional `personas` entries merged into the generated version-2
        routing.yaml (selectable via `--persona NAME`, `AGENT_CAT_PERSONA`, or
        a project `.agent-cat/routing.yaml`).
      '';
    };

    extraPackages = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [ ];
      example = lib.literalExpression "[ pkgs.cursor-agent-acp ]";
      description = ''
        Extra packages (such as additional ACP adapters) added to home.packages
        alongside agent-cat, wf, and acpAdapter.
      '';
    };

    stateDir = lib.mkOption {
      type = lib.types.addCheck lib.types.str (p: lib.hasPrefix "/" p);
      default = "${home}/.pi/agent/agent-cat";
      description = ''
        AGENT_CAT_STATE_DIR, the store of runs, artifacts and the manager
        journal. This is also what ext-pi assumes when the variable is unset;
        it is stated here so that the location is declared and not assumed.
      '';
    };

    routing = lib.mkOption {
      type = lib.types.nullOr lib.types.lines;
      default = null;
      description = ''
        Explicit raw YAML override for `${home}/.config/agent-cat/routing.yaml`.
        When non-null, replaces the generated localModel routing file. When both
        routing is null and localModel is false, routing.yaml is left alone.
      '';
    };

    piExtension = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Load agent-cat's ext-pi extension into programs.pi.
          Off by default because ext-pi imports @earendil-works/pi-ai,
          @earendil-works/pi-coding-agent, and @earendil-works/pi-tui from the
          agent-cat Pi fork rather than upstream @mariozechner/pi-coding-agent.
        '';
      };
    };

    emacs = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Add the wf Emacs client of agent-workflows to the Emacs load-path
          and require wf-service. See
          ../../editor/emacs/features/wf.nix, which reads this option.
        '';
      };

      dir = lib.mkOption {
        type = lib.types.str;
        default = "${inputs.agent-workflows}/emacs";
        internal = true;
        description = "The directory that holds wf.el, wf-manager.el and wf-service.el.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    modules.pi.extensions.agent-cat = lib.mkIf (piEnabled && cfg.piExtension.enable) {
      enable = lib.mkDefault true;
      package = extPi;
    };

    home-manager.users.${user} =
      { lib, ... }:
      {
        home.packages = [
          cfg.runner
          wf
          cfg.acpAdapter
        ]
        ++ lib.optional (cfg.pstackWfPackage != null) cfg.pstackWfPackage
        ++ lib.optional (cfg.acpBridgePackage != null) cfg.acpBridgePackage
        ++ cfg.extraPackages;

        # Installed as a private regular file (mode 0600, dir 0700) rather than a
        # world-readable store symlink, matching agent-cat's routing.yaml policy.
        home.activation.agentCatRouting = lib.mkIf (routingStoreFile != null) (
          lib.hm.dag.entryAfter [ "writeBoundary" ] ''
            install -d -m 0700 "${home}/.config/agent-cat"
            install -m 0600 "${routingStoreFile}" "${home}/.config/agent-cat/routing.yaml"
          ''
        );

        home.activation.agentCatAcpModels = lib.mkIf (cfg.acpModels != { }) (
          let
            acpModelsFile = pkgs.writeText "agent-cat-acp-models.json" (
              builtins.toJSON { models = cfg.acpModels; }
            );
          in
          lib.hm.dag.entryAfter [ "writeBoundary" ] ''
            install -d -m 0700 "${home}/.config/agent-cat"
            install -m 0600 "${acpModelsFile}" "${home}/.config/agent-cat/acp-models.json"
          ''
        );

        programs.pi.environment.variables = lib.optionalAttrs piEnabled {
          AGENT_CAT = lib.getExe cfg.runner;
          AGENT_CAT_STATE_DIR = cfg.stateDir;
        };
      };
  };
}
