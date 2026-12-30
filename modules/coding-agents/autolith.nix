# Autolith — self-modifying Common Lisp AI agent
# (https://github.com/lambda-symbolics/autolith).
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.autolith;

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

  initParts =
    lib.optional cfg.localModel localModelInit ++ lib.optional (cfg.initContent != "") cfg.initContent;

  initText = lib.concatStringsSep "\n" initParts;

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
    // cfg.environment;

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
        When localModel is false and initContent is empty, init.lisp is left
        unmanaged.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username} = {
      home.packages = [ wrappedPackage ];

      xdg.configFile."autolith/init.lisp" = lib.mkIf (initText != "") {
        text = initText;
      };
    };
  };
}
