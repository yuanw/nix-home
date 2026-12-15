{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.modules.antigravity-cli;

  psBin = if pkgs.stdenv.hostPlatform.isDarwin then "/bin/ps" else "${pkgs.procps}/bin/ps";

  # Emits an OSC 7577 program-resume report (`agy --conversation <uuid>`) on
  # behalf of the owning `agy` process so Rex can restore the exact conversation
  # after a server restart. No-op outside Rex (`OSC7577_TOKEN` unset) or without
  # a controlling terminal (e.g. `agy acp`). Paired with `resume.trust.agy` in
  # modules/terminal-multiplexer/rex.nix.
  rexResumeHook = pkgs.writeShellApplication {
    name = "agy-rex-resume";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.jq
    ];
    text = ''
      # agy expects valid JSON on stdout from every hook invocation.
      trap 'printf "{}\n"; exit 0' EXIT

      token="''${OSC7577_TOKEN:-}"
      if [ -z "$token" ]; then
        exit 0
      fi

      conv_id="$(jq -r '.conversationId // empty' 2>/dev/null || true)"
      if [ -z "$conv_id" ]; then
        exit 0
      fi

      # Hooks run under `sh -c`, so walk up ppid to find the owning `agy` PID.
      agy_pid=""
      pid="$$"
      for _ in 1 2 3 4 5 6 7 8; do
        ppid="$(${psBin} -o ppid= -p "$pid" 2>/dev/null | tr -d ' ' || true)"
        if [ -z "$ppid" ] || [ "$ppid" -le 1 ] 2>/dev/null; then
          break
        fi
        comm="$(${psBin} -o comm= -p "$ppid" 2>/dev/null || true)"
        comm="''${comm#"''${comm%%[![:space:]]*}"}"
        comm="''${comm%"''${comm##*[![:space:]]}"}"
        if [ "''${comm##*/}" = "agy" ]; then
          agy_pid="$ppid"
          break
        fi
        pid="$ppid"
      done

      if [ -z "$agy_pid" ]; then
        exit 0
      fi

      # argv = ["agy", "--conversation", conv_id]
      # "agy" -> YWd5, "--conversation" -> LS1jb252ZXJzYXRpb24=
      conv_b64="$(printf '%s' "$conv_id" | base64 | tr -d '\r\n')"
      now="$(date +%s)"
      body="pid=''${agy_pid}:time=''${now}:argv=YWd5,LS1jb252ZXJzYXRpb24=,''${conv_b64}"

      # printf is a bash builtin, keeping the token out of process arguments.
      mac="$(printf '%s:%s' "$body" "$token" | sha256sum | cut -c1-64)"

      # \033\134 is ST (ESC \), written in octal to avoid SC1003 on \\'.
      ( printf '\033]7577;%s:mac=%s\033\134' "$body" "$mac" >/dev/tty ) 2>/dev/null || true
    '';
  };

  rexResumeHandler = [
    {
      type = "command";
      command = lib.getExe rexResumeHook;
      timeout = 5;
    }
  ];

  # Mitigates google-antigravity/antigravity-cli#1641 (O(N^2) task-*.log rewrites)
  # and #1486 (\r spinner SQLite WAL storms) until upstream lands native O_APPEND.
  ssdGuardHook = pkgs.writers.writePython3Bin "agy-ssd-guard" {
    doCheck = false;
  } (builtins.readFile ./agy-ssd-guard.py);

  hooksAttrs =
    lib.optionalAttrs config.modules.rex.enable {
      rex-resume = {
        SessionStart = rexResumeHandler;
        PreInvocation = rexResumeHandler;
      };
    }
    // lib.optionalAttrs cfg.ssdGuard.enable {
      task-log-ssd-guard = {
        PreToolUse = [
          {
            matcher = "run_command";
            hooks = [
              {
                type = "command";
                command = "${lib.getExe ssdGuardHook} hook";
                timeout = 10;
              }
            ];
          }
        ];
        Stop = [
          {
            type = "command";
            command = "${lib.getExe ssdGuardHook} hook";
            timeout = 10;
          }
        ];
      };
    };
in
{
  options.modules.antigravity-cli = {
    enable = lib.mkEnableOption "antigravity-cli";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.llm-agents.antigravity-cli;
      description = "Which antigravity-cli package to use; provides the `agy` command.";
    };

    plugins = lib.mkOption {
      type = lib.types.attrsOf (lib.types.nullOr lib.types.path);
      default = {
        pstack = inputs.pstack-all + /harness/pstack/antigravity;
      };
      description = "Antigravity plugin directories linked into ~/.gemini/config/plugins/<name> via agent-bundle. Set an entry to null to omit it.";
    };

    ssdGuard.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable PreToolUse/Stop hook mitigating agy task-*.log O(N^2) write amplification (google-antigravity/antigravity-cli#1641).";
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.users.${config.my.username} = {
      home.packages = [ cfg.package ];

      # The prompt set is rendered into every enabled tool's skills dir by
      # agent-bundle (see modules/coding-agents/pi). antigravity-cli
      # contributes its own tools entry (skills -> ~/.gemini/config/skills,
      # plugins -> ~/.gemini/config/plugins, MCP -> ~/.gemini/config/mcp_config.json).
      programs.agent-bundle = {
        tools = [ "antigravity" ];
        plugins = lib.mapAttrsToList (name: source: {
          inherit name source;
          pluginDirs = [ ".gemini/config/plugins" ];
        }) (lib.filterAttrs (_: v: v != null) cfg.plugins);
      };

      home.file.".gemini/config/hooks.json" = lib.mkIf (hooksAttrs != { }) {
        text = builtins.toJSON hooksAttrs;
      };
    };
  };
}
