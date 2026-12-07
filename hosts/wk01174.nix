{
  inputs,
  inputs',
  config,
  pkgs,
  ...
}:
{

  imports = [
    inputs.self.myModules.common
    inputs.self.myModules.darwin
    (inputs.nix-home-private + "/modules/work.nix")
  ];
  users.users.${config.my.username}.uid = 505;
  my = {
    username = "yuanwang";
    name = "Yuan Wang";
    email = "yuan.wang@workiva.com";
    hostname = "WK01174";
    gpgKey = "19AD3F6B1A5BF3BF";
    workspaceDirectory = "workspaces";
    homeDirectory = "/Users/yuanwang";
  };

  # GC / store dedup run on the Sunday schedule set in modules/macintosh.nix.
  # They were disabled here for years because the stock nix-collect-garbage and
  # nix-store --optimise froze this machine under load; if the fast ones do it
  # again, put `launchd.daemons.fast-nix-{gc,optimise}.serviceConfig.Disabled =
  # true;` back.
  #curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix | sh -s -- repair sequoia --move-existing-users
  ids.uids.nixbld = 350;
  ids.gids.nixbld = 30000;
  environment.systemPath = [
    "/opt/homebrew/bin"
    "/opt/homebrew/sbin"
  ];
  home-manager.users.${config.my.username} = {
    programs.git = {
      settings = {
        github.user = "yuanwang-wf";
        # url."git@github.com:".insteadOf = "https://github.com";
      };
    };
    home.packages = [
      (pkgs.writeShellScriptBin "pi-review" (builtins.readFile ../scripts/pi-review))
    ];
  };
  environment.casks = with inputs'.nix-casks.packages; [
    ungoogled-chromium
    slack
    vlc
  ];
  modules = {
    # common = {
    #   enable = true;
    #   supportLocalVirtualBuilder = true;
    # };
    betterdisplay.enable = true;
    rex.enable = true;
    h.enable = true;
    cursor.enable = true;
    hunk.enable = true;
    open-code-review = {
      enable = true;
      settings = {
        provider = "dgx-spark";
        custom_providers.dgx-spark = {
          url = "http://dgx-spark.local:8888/v1";
          protocol = "openai";
          model = "Qwen3.8-Flash-Next";
          api_key = "not-needed";
          timeout_sec = 600;
        };
      };
    };
    speak2text = {
      enable = false;
      flavor = "parakeet-mlx";
      parakeetServer = true; # ← enables the server
      parakeetServerPort = 5092; # ← default, optional
    };
    transcribe.enable = true; # → transcribe, yt-dlp-librewolf
    mics-skills = {
      enable = true;
      skillDirs = [
        ".pi/agent/skills"
        ".cursor/skills"
      ];
    };
    pi = {
      enable = true;
      defaultProvider = "cursor-agent";
      defaultModel = "default";
      extensions.cursor-agent.enable = true;
      extensions.subagents.enable = true;
      # Cursor's agent shares Pi's mcpServers through ~/.cursor/mcp.json.
      linkCursorMcp = true;
      rawSkills = [
        pkgs.pi-extensions.pi-interactive-shell
      ];
    };
    # agent-cat / wf / pi-acp with Cursor + Anthropic Claude personas.
    # Auth is already in ~/.pi/agent/auth.json (cursor-agent + anthropic oauth);
    # pi-acp inherits it — no OpenRouter / agy / extraSecrets needed on this host.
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
        piAcp = "acp:${pkgs.pi-acp}/bin/pi-acp";
      in
      {
        enable = true;
        defaultPersona = "cursor";

        extraEngines = {
          cursor = {
            backend = piAcp;
            provider = "cursor";
          };
          anthropic = {
            backend = piAcp;
            provider = "anthropic";
          };
        };

        extraModels = {
          cursor-default = {
            engine = "cursor";
            select = [ { exact = "cursor-agent/default"; } ];
          };
          claude-opus = {
            engine = "anthropic";
            select = [ { exact = "anthropic/claude-opus-5-5"; } ];
          };
          claude-sonnet = {
            engine = "anthropic";
            select = [ { exact = "anthropic/claude-sonnet-5-5"; } ];
          };
          claude-fable = {
            engine = "anthropic";
            select = [ { exact = "anthropic/claude-fable-5-2"; } ];
          };
        };

        extraPersonas = {
          cursor = {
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
          claude = {
            engines = [ "anthropic" ];
            models = [
              "claude-opus"
              "claude-sonnet"
              "claude-fable"
            ];
            profiles = {
              deep = rung "claude-opus" "high";
              balanced = rung "claude-sonnet" "medium";
              review = rung "claude-opus" "high";
              reasoning = rung "claude-opus" "high";
              coding = rung "claude-sonnet" "medium";
              deep-thinker = rung "claude-opus" "high";
              opus = rung "claude-opus" "high";
              fable = rung "claude-fable" "medium";
              "gpt-5.5-pro" = rung "claude-opus" "high";
              "gemini-3.1-pro-preview" = rung "claude-sonnet" "high";
              worker = rung "claude-sonnet" "medium";
              partner = rung "claude-opus" "high";
              translate-en = rung "claude-opus" "high";
              translate-en-back = rung "claude-sonnet" "high";
              translate-en-verify = rung "claude-opus" "high";
            };
          };
        };
      };
    browsers = {
      librewolf = {
        enable = true;
        spookfox.enable = true;
      };
      ladybird.enable = true;
      defaultBrowser = "librewolf";
    };
    secrets.agenix = {
      enable = true;
    };
    neru.enable = true;
    brew = {
      enable = true;
      # taps = [ "homebrew/core" "homebrew/cask" ];
      casks = [
        "karabiner-elements"
        "viscosity"
      ];
      brews = [
        "redis"
      ];
    };
    editors.emacs = {
      enable = true;
      enableService = true;
      enableLatex = true;
    };
    # health.enable = true;
    dev = {
      dart.enable = true;
      java.enable = true;
      gcloud.enable = true;
      go.enable = true;
      playwright.enable = true;
      podman.enable = true;
      python.enable = true;
      kotlin.enable = true;
    };
    tmux = {
      enable = false;
      mainWorkspaceDir = "$HOME/workspaces";
      whichKey.enable = true;
    };
    terminal = {
      enable = true;
    };
    vicinae = {
      enable = true;
      passExtension.enable = true;
      settings.global_shortcuts.toggle = "cmd+space";
    };
    wm = {
      # yabai.enable = true;
      # yabai.enableJankyborders = true;
      omniwm = {
        enable = true;
        # Three-monitor laptop topology (LG left, BenQ Middel, build-in on the right); UUIDs are
        # resolved automatically by omniwm-sync-displays.
        # Display UUIDs are resolved by name on this host via omniwm-sync-displays.
        routingMonitors = [
          {
            name = "LG HDR 4K";
            gridColumn = 0;
            gridRow = 0;
          }
          {
            name = "BenQ RD280U";
            gridColumn = 1;
            gridRow = 0;
          }
          {
            name = "Built-in Retina Display";
            gridColumn = 2;
            gridRow = 0;
          }
        ];
        workspaceMonitors = [
          {
            type = "specificDisplay";
            name = "BenQ RD280U";
          } # 1
          {
            type = "specificDisplay";
            name = "BenQ RD280U";
          } # 2
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 3
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 4
          { type = "main"; } # 5
          { type = "main"; } # 6
          {
            type = "specificDisplay";
            name = "LG HDR 4K";
          } # 7
          {
            type = "specificDisplay";
            name = "BenQ RD280U";
          } # 8
          {
            type = "specificDisplay";
            name = "Built-in Retina Display";
          } # 9
        ];
      };
    };

    work = {
      enable = true;
      datadogMcp.enable = true;
      slackMcp.enable = true;
      includeTrio = true;
      atlassianMcp.enable = true;
      atlassianMcp.readOnly = false;
    };
  };
}
