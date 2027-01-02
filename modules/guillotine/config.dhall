-- Typed Guillotine configuration in Dhall.
-- Receives host-specific values from Nix (`NixEnv`) and returns a validated
-- `Schema.GuillotineConfig` compiled to `~/.config/guillotine/config.toml`.

let Schema = ./schema.dhall

let NixEnv =
      { wmEnabled : Bool
      , launcherEnabled : Bool
      , summonHotkey : Text
      , defaultBrowserCmd : Text
      , rexApp : Text
      , workspaceHotkeys : List (Schema.MapEntry Text)
      , extraHotkeys : List (Schema.MapEntry Text)
      , barEnabled : Bool
      , barPosition : Text
      , barHeight : Natural
      , barWidth : Natural
      , passBin : Text
      , passwordStoreDir : Text
      , workspaceMonitors : List (Schema.MapEntry Text)
      }

let kv =
      λ(k : Text) → λ(v : Text) → { mapKey = k, mapValue = v }

let kvs =
      λ(k : Text) → λ(v : List Text) → { mapKey = k, mapValue = v }

let pointerHotkeys
    : List (Schema.MapEntry Text)
    = [ kv "F11" "recursive_grid --cursor-selection-mode hold"
      , kv "F12" "scroll"
      , kv "Cmd+Shift+G" "__disabled__"
      , kv "Cmd+Shift+C" "__disabled__"
      ]

let wmHotkeys
    : NixEnv → List (Schema.MapEntry Text)
    = λ(env : NixEnv) →
        [ -- App launcher chords (formerly modules/wm/skhd-launcher.nix)
          kv "Shift+Ctrl+Alt+E" "shell:emacsclient -c -a 'emacs'"
        , kv "Shift+Ctrl+Alt+Cmd+E" "shell:emacsclient --eval \"(emacs-everywhere)\""
        , kv "Shift+Ctrl+Alt+O" "shell:org-capture"
        , kv "Shift+Ctrl+Alt+F" "shell:${env.defaultBrowserCmd}"
        , kv "Shift+Ctrl+Alt+V" "shell:osascript -e 'tell application \"Viscosity\" to connect \"work\"'"
        , kv "Shift+Ctrl+Alt+L" "shell:pmset displaysleepnow"
        , kv "Shift+Ctrl+Alt+H" "shell:open -a ${env.rexApp}"
        , kv "Shift+Ctrl+Alt+S" "shell:screencapture -ic"
        , kv "Shift+Ctrl+Alt+I" "shell:screencapture -i /tmp/$(date +%s).png"
        , kv "Shift+Ctrl+Alt+C" "shell:screencapture /tmp/$(date +%s).png"
        , kv "Shift+Ctrl+Alt+R" "shell:launchctl kickstart -k \"gui/$(id -u)/org.nixos.guillotine\" && osascript -e 'display notification \"restarted Guillotine\"'"
          -- Window focus & movement
        , kv "Shift+Ctrl+Alt+J" "wm:focus-window down-or-top"
        , kv "Shift+Ctrl+Alt+K" "wm:focus-window up-or-bottom"
        , kv "Shift+Alt+H" "wm:move-column left"
        , kv "Shift+Alt+J" "wm:move-column down"
        , kv "Shift+Alt+K" "wm:move-column up"
        , kv "Shift+Alt+L" "wm:move-column right"
        , kv "Shift+Cmd+H" "wm:move left"
        , kv "Shift+Cmd+J" "wm:move down"
        , kv "Shift+Cmd+K" "wm:move up"
        , kv "Shift+Cmd+L" "wm:move right"
          -- Sizing & layout
        , kv "Shift+Alt+0" "wm:balance-sizes"
        , kv "Shift+Alt+Up" "wm:toggle-fullscreen"
        , kv "Shift+Alt+Left" "wm:cycle-size backward"
        , kv "Shift+Alt+Right" "wm:cycle-size forward"
        , kv "Shift+Alt+A" "wm:resize horizontal grow"
        , kv "Shift+Alt+D" "wm:resize horizontal grow"
        , kv "Shift+Alt+W" "wm:resize vertical grow"
        , kv "Shift+Alt+S" "wm:resize vertical grow"
        , kv "Shift+Cmd+A" "wm:resize horizontal shrink"
        , kv "Shift+Cmd+D" "wm:resize horizontal shrink"
        , kv "Shift+Cmd+W" "wm:resize vertical shrink"
        , kv "Shift+Cmd+S" "wm:resize vertical shrink"
        , kv "Shift+Alt+E" "wm:toggle-workspace-layout"
          -- Workspaces
        , kv "Cmd+Alt+X" "wm:focus previous"
        , kv "Cmd+Alt+Z" "wm:switch-workspace prev"
        , kv "Cmd+Alt+C" "wm:switch-workspace next"
          -- Monitors
        , kv "Ctrl+Alt+X" "wm:focus-monitor last"
        , kv "Ctrl+Alt+Z" "wm:focus-monitor prev"
        , kv "Ctrl+Alt+C" "wm:focus-monitor next"
        , kv "Cmd+Alt+Shift+H" "wm:move-to-monitor left"
        , kv "Cmd+Alt+Shift+J" "wm:move-to-monitor down"
        , kv "Cmd+Alt+Shift+K" "wm:move-to-monitor up"
        , kv "Cmd+Alt+Shift+L" "wm:move-to-monitor right"
          -- Float, palette, overview, desktop shell
        , kv "Cmd+Alt+Shift+T" "wm:toggle-focused-window-floating"
        , kv "Cmd+Alt+Shift+P" "wm:open-command-palette"
        , kv "Cmd+Alt+Shift+O" "wm:toggle-overview"
        , kv "Cmd+Alt+Shift+B" "bar:toggle"
        , kv "Alt+Return" "quake:toggle"
        ] # env.workspaceHotkeys

in  λ(env : NixEnv) →
      let activeWmHotkeys =
            if env.wmEnabled then wmHotkeys env else [] : List (Schema.MapEntry Text)

      let activeLauncherHotkeys =
            if env.launcherEnabled
            then [ kv env.summonHotkey "launcher:toggle" ]
            else [] : List (Schema.MapEntry Text)

      in  { general =
            { passthrough_unbounded_keys = True
            , should_exit_after_passthrough = False
            , hide_overlay_in_screen_share = True
            }
          , hotkeys =
              pointerHotkeys # activeWmHotkeys # activeLauncherHotkeys # env.extraHotkeys
          , macros =
            [ kvs "move_and_scroll" [ "action move_mouse --selection", "scroll" ] ]
          , recursive_grid =
            { enabled = True
            , grid_cols = 4
            , grid_rows = 3
            , keys = "ldpzhtnsmgfv"
            , min_size_width = 1
            , min_size_height = 1
            , max_depth = 10
            , hotkeys =
              [ kvs "Escape" [ "idle" ]
              , kvs "`" [ "toggle-cursor-follow-selection" ]
              , kvs "Tab" [ "toggle-cursor-follow-selection" ]
              , kvs "x" [ "action move_mouse --center" ]
              , kvs "q" [ "action reset" ]
              , kvs "o" [ "action move_mouse_relative --dx=0 --dy=-25" ]
              , kvs "a" [ "action move_mouse_relative --dx=0 --dy=25" ]
              , kvs "i" [ "action move_mouse_relative --dx=-25 --dy=0" ]
              , kvs "e" [ "action move_mouse_relative --dx=25 --dy=0" ]
              , kvs "Shift+o" [ "action move_mouse_relative --dx=0 --dy=-5" ]
              , kvs "Shift+a" [ "action move_mouse_relative --dx=0 --dy=5" ]
              , kvs "Shift+i" [ "action move_mouse_relative --dx=-5 --dy=0" ]
              , kvs "Shift+e" [ "action move_mouse_relative --dx=5 --dy=0" ]
              , kvs "," [ "action move_mouse_relative --dx=-10 --dy=0" ]
              , kvs "." [ "action move_mouse_relative --dx=10 --dy=0" ]
              , kvs ";" [ "action move_mouse_relative --dx=0 --dy=-10" ]
              , kvs "'" [ "action move_mouse_relative --dx=0 --dy=10" ]
              , kvs "Space" [ "action left_click", "idle" ]
              , kvs "Shift+Space" [ "action left_click" ]
              , kvs "Shift+r" [ "action middle_click" ]
              , kvs "r" [ "action right_click" ]
              , kvs "Ctrl+D" [ "action scroll_up" ]
              , kvs "Ctrl+G" [ "action scroll_down" ]
              , kvs "Ctrl+B" [ "action scroll_left" ]
              , kvs "Ctrl+V" [ "action scroll_right" ]
              , kvs "Ctrl+U" [ "action page_up" ]
              , kvs "Ctrl+Shift+D" [ "action page_down" ]
              , kvs "Ctrl+S" [ "macro move_and_scroll" ]
              , kvs "Ctrl+C" [ "idle" ]
              , kvs "Shift+L" [ "__disabled__" ]
              , kvs "Shift+M" [ "__disabled__" ]
              , kvs "Shift+U" [ "__disabled__" ]
              ]
            , ui =
              { line_width = 1
              , font_size = 10
              , font_family = "PragmataProMonoLiga-Bold"
              , text_color = "#00000000"
              , highlight_color = "#33FFFFFF"
              , sub_key_preview = False
              , sub_key_preview_font_size = 8
              }
            }
          , scroll =
            { scroll_step = 100
            , scroll_step_half = 500
            , scroll_step_full = 1000000
            , invert_scroll = False
            , hotkeys =
              [ kvs "Escape" [ "idle" ]
              , kvs "d" [ "action move_mouse_relative --dx=0 --dy=-25" ]
              , kvs "t" [ "action move_mouse_relative --dx=0 --dy=25" ]
              , kvs "h" [ "action move_mouse_relative --dx=-25 --dy=0" ]
              , kvs "n" [ "action move_mouse_relative --dx=25 --dy=0" ]
              , kvs "l" [ "action scroll_up" ]
              , kvs "p" [ "action scroll_down" ]
              , kvs "b" [ "action scroll_left" ]
              , kvs "v" [ "action scroll_right" ]
              , kvs "u" [ "action page_up" ]
              , kvs "Shift+G" [ "action page_down" ]
              , kvs "gg" [ "__disabled__" ]
              , kvs "Space" [ "action left_click", "idle" ]
              , kvs "f" [ "recursive_grid --cursor-selection-mode hold" ]
              , kvs "x" [ "action move_mouse --center" ]
              , kvs "z" [ "action reset" ]
              , kvs "Shift+L" [ "__disabled__" ]
              , kvs "Shift+R" [ "__disabled__" ]
              , kvs "Shift+M" [ "__disabled__" ]
              , kvs "Shift+I" [ "__disabled__" ]
              , kvs "Shift+U" [ "__disabled__" ]
              ]
            }
          , mode_indicator =
            { scroll = { enabled = True, text = "Scroll" }
            , recursive_grid = { enabled = False, text = "Recursive Grid" }
            , ui =
              { font_size = 10
              , indicator_x_offset = +20
              , indicator_y_offset = +20
              }
            }
          , shell =
            { bar =
              { enabled = env.barEnabled
              , position = env.barPosition
              , height = env.barHeight
              , width = env.barWidth
              }
            }
          , launcher =
            { pass =
              { pass_bin = env.passBin
              , password_store_dir = env.passwordStoreDir
              }
            }
          , wm =
            { workspace_monitors = env.workspaceMonitors
            }
          }
          : Schema.GuillotineConfig
