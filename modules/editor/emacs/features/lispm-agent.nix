{
  nixConfig,
  lib,
  ...
}:

let
  enableMeridian = lib.attrByPath [ "modules" "meridian" "enable" ] false nixConfig;
  meridianPort = lib.attrByPath [ "modules" "meridian" "port" ] 3457 nixConfig;
  enableOllama = lib.attrByPath [ "modules" "ai" "enableOllama" ] false nixConfig;
in
{
  # Load on demand via `M-x lispm' / `M-x lispm-resume' instead of eagerly at
  # startup.
  requireEpkgs = false;

  epkgs = epkgs: [
    epkgs.lispm-agent
  ];

  elisp = ''
    (use-package lispm-agent
      :commands (lispm
                 lispm-resume
                 lispm-backend-form
                 lispm-mode-line-mode)
      :config
      (add-to-list 'lispm-backends
                   '(dgx-spark
                     :api openai
                     :url "http://dgx-spark.local:8888/v1"
                     :model "Inkling-2-Mini"
                     :models ("Inkling-2-Mini"
                              "Inkling-2-Mini-Abliterated")
                     :key "not-needed"
                     :features (streaming)))
      ${lib.optionalString enableOllama ''
        (add-to-list 'lispm-backends
                     '(ollama
                       :api openai
                       :url "http://127.0.0.1:11434/v1"
                       :model "qwen3-coder"
                       :key "ollama"
                       :features (streaming)))
      ''}
      ${lib.optionalString enableMeridian ''
        (add-to-list 'lispm-backends
                     '(meridian-agy
                       :api anthropic
                       :url "http://127.0.0.1:${toString meridianPort}"
                       :model "gemini-4-neon-medium"
                       :models ("gemini-3.8-flash-low"
                                "gemini-3.8-flash-medium"
                                "gemini-3.8-flash-high"
                                "gemini-4-neon-low"
                                "gemini-4-neon-medium"
                                "gemini-4-neon-high"
                                "gemini-4-neon-xhigh")
                       :key "local-placeholder"
                       :features (streaming tool-errors)))
        (unless lispm-backend
          (setq lispm-backend 'meridian-agy))
      ''})
  '';
}
