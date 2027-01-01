# Autolith — self-modifying Common Lisp AI agent
# (https://github.com/lambda-symbolics/autolith).
{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.modules.autolith;
  user = config.my.username;

  localModelInit = ''
    ;; Local DGX Spark / TensorFold OpenAI-compatible endpoint
    ;; (matches modules/coding-agents/pi/providers/dgx-spark.nix).
    (register-openai-compatible-provider
     :name "dgx-spark"
     :endpoint "http://dgx-spark.local:8888/v1/chat/completions"
     :models-endpoint "http://dgx-spark.local:8888/v1/models"
     :models '((:name "Inkling-2-Mini-Abliterated" :context-window 262144)
               (:name "Inkling-2-Mini" :context-window 262144))
     :api-key-environment-variable "DGX_SPARK_API_KEY")
  '';

  acpLodeInit = ''
    ;; Agent Client Protocol (ACP) provider lode (yuanw/autolith-acp).
    (autolith::declare-lode
     :system "autolith-acp"
     :source '(:file "${cfg.acp.package}/share/autolith/lodes/autolith-acp/"))
  '';

  initParts =
    lib.optional cfg.localModel localModelInit
    ++ lib.optional cfg.acp.enable acpLodeInit
    ++ lib.optional (cfg.initContent != "") cfg.initContent;

  initText = lib.concatStringsSep "\n" initParts;

  # Literal MCP env/header values become AUTOLITH_MCP_<server>_<KEY> process
  # vars; mcp.sexp references them via (TARGET :environment SOURCE).
  mcpProcessEnv = inputs.agent-bundle.lib.autolithProcessEnvironment (
    inputs.agent-bundle.lib.normalizeServers cfg.mcpServers
  );

  envVars =
    lib.optionalAttrs cfg.localModel {
      DGX_SPARK_API_KEY = "not-needed";
    }
    // lib.optionalAttrs (cfg.defaultProvider != null) {
      AUTOLITH_MODEL_PROVIDER = cfg.defaultProvider;
    }
    // lib.optionalAttrs (cfg.defaultModel != null) {
      AUTOLITH_MODEL = cfg.defaultModel;
    }
    // cfg.environment
    // mcpProcessEnv;

  wrappedPackage =
    if envVars == { } then
      cfg.package
    else
      pkgs.symlinkJoin {
        name = "${cfg.package.name or "autolith"}-wrapped";
        paths = [ cfg.package ];
        nativeBuildInputs = [ pkgs.makeWrapper ];
        postBuild = ''
          rm "$out/bin/autolith"
          makeWrapper "${cfg.package}/bin/autolith" "$out/bin/autolith" \
            ${lib.concatStringsSep " \\\n          " (
              lib.mapAttrsToList (k: v: "--set-default ${lib.escapeShellArg k} ${lib.escapeShellArg v}") envVars
            )}
        '';
      };
in
{
  options.modules.autolith = {
    enable = lib.mkEnableOption "autolith";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.llm-agents.autolith;
      description = "Which Autolith package to install.";
    };

    localModel = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Register the local DGX Spark / TensorFold OpenAI-compatible endpoint
        (`dgx-spark`) in $XDG_CONFIG_HOME/autolith/init.lisp.
      '';
    };

    defaultProvider = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "dgx-spark";
      description = "Default provider passed via AUTOLITH_MODEL_PROVIDER.";
    };

    defaultModel = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "Inkling-2-Mini-Abliterated";
      description = "Default model passed via AUTOLITH_MODEL.";
    };

    environment = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      example = lib.literalExpression ''
        {
          AUTOLITH_CLASSIFIER_MODEL = "dgx-spark/Inkling-2-Mini-Abliterated";
          AUTOLITH_ANNEALING_MODEL = "dgx-spark/Inkling-2-Mini-Abliterated";
        }
      '';
      description = "Session environment variables for Autolith.";
    };

    mcpServers = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf lib.types.anything);
      default = { };
      example = lib.literalExpression ''
        {
          Amplitude = {
            type = "http";
            url = "https://mcp.amplitude.com/mcp";
          };
        }
      '';
      description = ''
        MCP servers rendered only as `~/.config/autolith/mcp.sexp` (via
        agent-bundle's autolith target). Not shared onto pi/cursor mcp.json —
        those stay with programs.pi / linkCursorMcp.
      '';
    };

    acp = {
      enable = lib.mkEnableOption "autolith-acp (Agent Client Protocol provider lode for Autolith)";

      package = lib.mkOption {
        type = lib.types.package;
        default = pkgs.autolith-acp;
        description = "Which autolith-acp lode package to declare in init.lisp.";
      };

      backendsConfig = lib.mkOption {
        type = lib.types.lines;
        default = "";
        example = lib.literalExpression ''
          '''
            (:autolith-acp-backends
             :version 1
             :backends
             ((:name "opencode"
               :provider-name "opencode"
               :command "opencode"
               :arguments ("acp")
               :default-model "opencode-go/deepseek-v4.1-flash"
               :models ("opencode-go/deepseek-v4.1-flash"))))
          '''
        '';
        description = ''
          Declarative S-expression content written to
          $XDG_CONFIG_HOME/autolith/acp-backends.sexp. Left unmanaged when empty.
        '';
      };
    };

    initContent = lib.mkOption {
      type = lib.types.lines;
      default = "";
      example = lib.literalExpression ''
        '''
          (setf *default-model* "Inkling-2-Mini-Abliterated")
        '''
      '';
      description = ''
        Extra Lisp forms appended to $XDG_CONFIG_HOME/autolith/init.lisp.
        When localModel is false, acp.enable is false, and initContent is empty,
        init.lisp is left unmanaged.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${user} =
      let
        # Render Autolith MCP alone. Putting servers on programs.agent-bundle.mcpServers
        # would also emit pi/cursor mcp.json (tools merge across modules) and
        # conflict with programs.pi.linkCursorMcp / programs.pi.mcpServers.
        autolithMcpBundle =
          if cfg.mcpServers == { } then
            null
          else
            inputs.agent-bundle.lib.mkAgentBundlePackage pkgs {
              name = "autolith-mcp";
              tools = [ "autolith" ];
              mcpServers = cfg.mcpServers;
            };
      in
      {
        home.packages = [ wrappedPackage ];

        xdg.configFile."autolith/init.lisp" = lib.mkIf (initText != "") {
          text = initText;
        };

        xdg.configFile."autolith/acp-backends.sexp" =
          lib.mkIf (cfg.acp.enable && cfg.acp.backendsConfig != "")
            {
              text = cfg.acp.backendsConfig;
            };

        home.file.".config/autolith/mcp.sexp" = lib.mkIf (autolithMcpBundle != null) {
          source = "${autolithMcpBundle}/autolith/mcp.sexp";
        };

        # Skills only via agent-bundle. Pi/cursor keep owning their mcp.json
        # (pi-flake); Autolith MCP is the home.file above.
        programs.agent-bundle = {
          enable = true;
          tools = [ "autolith" ];
          prompts = lib.mkDefault (
            import ./prompts {
              inherit lib;
              agent-bundle = inputs.agent-bundle.lib;
              inherit (inputs)
                janestreet-skills
                humanizer
                i-have-adhd
                emacs-skills
                cursor-plugins
                ;
            }
          );
        };
      };
  };
}
