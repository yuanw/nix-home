-- Typed Dhall schema for Guillotine runtime TOML configuration.
-- Compiled at Nix build time via `dhall-to-toml` in `modules/guillotine/default.nix`.

let MapEntry = λ(v : Type) → { mapKey : Text, mapValue : v }

let GeneralConfig =
      { passthrough_unbounded_keys : Bool
      , should_exit_after_passthrough : Bool
      , hide_overlay_in_screen_share : Bool
      }

let RecursiveGridUiConfig =
      { line_width : Natural
      , font_size : Natural
      , font_family : Text
      , text_color : Text
      , highlight_color : Text
      , sub_key_preview : Bool
      , sub_key_preview_font_size : Natural
      }

let RecursiveGridConfig =
      { enabled : Bool
      , grid_cols : Natural
      , grid_rows : Natural
      , keys : Text
      , min_size_width : Natural
      , min_size_height : Natural
      , max_depth : Natural
      , hotkeys : List (MapEntry (List Text))
      , ui : RecursiveGridUiConfig
      }

let ScrollConfig =
      { scroll_step : Natural
      , scroll_step_half : Natural
      , scroll_step_full : Natural
      , invert_scroll : Bool
      , hotkeys : List (MapEntry (List Text))
      }

let ModeIndicatorEntry =
      { enabled : Bool
      , text : Text
      }

let ModeIndicatorUiConfig =
      { font_size : Natural
      , indicator_x_offset : Integer
      , indicator_y_offset : Integer
      }

let ModeIndicatorConfig =
      { scroll : ModeIndicatorEntry
      , recursive_grid : ModeIndicatorEntry
      , ui : ModeIndicatorUiConfig
      }

let ShellBarConfig =
      { enabled : Bool
      , position : Text
      , height : Natural
      , width : Natural
      }

let ShellConfig =
      { bar : ShellBarConfig
      }

let PassConfig =
      { pass_bin : Text
      , password_store_dir : Text
      }

let LauncherConfig =
      { pass : PassConfig
      }

let WmConfig =
      { workspace_monitors : List (MapEntry Text)
      }

let GuillotineConfig =
      { general : GeneralConfig
      , hotkeys : List (MapEntry Text)
      , macros : List (MapEntry (List Text))
      , recursive_grid : RecursiveGridConfig
      , scroll : ScrollConfig
      , mode_indicator : ModeIndicatorConfig
      , shell : ShellConfig
      , launcher : LauncherConfig
      , wm : WmConfig
      }

let NixEnv =
      { wmEnabled : Bool
      , launcherEnabled : Bool
      , summonHotkey : Text
      , defaultBrowserCmd : Text
      , rexApp : Text
      , workspaceHotkeys : List (MapEntry Text)
      , extraHotkeys : List (MapEntry Text)
      , barEnabled : Bool
      , barPosition : Text
      , barHeight : Natural
      , barWidth : Natural
      , passBin : Text
      , passwordStoreDir : Text
      , workspaceMonitors : List (MapEntry Text)
      }

in  { MapEntry
    , GeneralConfig
    , RecursiveGridUiConfig
    , RecursiveGridConfig
    , ScrollConfig
    , ModeIndicatorEntry
    , ModeIndicatorUiConfig
    , ModeIndicatorConfig
    , ShellBarConfig
    , ShellConfig
    , PassConfig
    , LauncherConfig
    , WmConfig
    , GuillotineConfig
    , NixEnv
    }
