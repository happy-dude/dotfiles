{
  config,
  lib,
  pkgs,
  ...
}: let
  ghostty = config.programs.ghostty.settings;
  scheme = "DotfilesGruvboxDark.colorscheme";
  preset = "kwi/presets/dotfiles-fish-login.preset";
  tabs = "Shortcuts/org.kde.kwi.tabs";
  panes = "Shortcuts/org.kde.kwi.panes";
  terminal = "Shortcuts/org.kde.kwi.terminal";
  chord = key: "Ctrl+`, ${key}";
  alternate = key: {AlternateShortcut = chord key;};
in {
  # The read-only stock scheme is the Konsole edition of Ghostty's Gruvbox Dark.
  # ref: https://github.com/ghostty-org/ghostty/blob/90c60853de95b1131cb560f443e429b22950bf1f/build.zig.zon#L192-L195
  xdg.dataFile."kwi/color-schemes/stock/${scheme}".source = pkgs.fetchurl {
    name = scheme;
    url = "https://raw.githubusercontent.com/mbadolato/iTerm2-Color-Schemes/9ad0646b877dbc8162360d2d2be45feba568262e/konsole/Gruvbox%20Dark.colorscheme";
    hash = "sha256-kUdiCYxPWsEyDGtKAjXXsgkre+zMpoZYP77LSeir6L8=";
  };

  programs.plasma = {
    configFile.kwiterminalrc = {
      Appearance = {
        UseSystemFont = false;
        FontFamily = lib.head (lib.toList ghostty.font-family);
        FontPointSize = lib.last (lib.toList ghostty.font-size);
        ColorScheme = "konsole:${scheme}";
        TabBarPosition = "Top";
        AutoHideTabBar = false;
        ShowPaneHeaders = false;
      };
      Behavior.ConfirmMultilinePaste = false;
      # Kwi selects presets by file URL, not by their display name. The URL
      # must equal the one Kwi derives from the preset's absolute path under
      # its data directory; any other spelling falls back to System Shell.
      # ref: https://invent.kde.org/utilities/kwi/-/blob/a8a75669784bb03be46500d4dce68cbee770e531/src/settings/TerminalPresets.cpp#L63-64
      Presets.DefaultPreset = "file://${config.xdg.dataHome}/${preset}";
    };

    configFile.kwirc =
      {
        "${tabs}/new_window" = alternate "N";
        "${tabs}/new_tab" = alternate "T";
        "${panes}/split_right" = alternate "\\";
        "${panes}/split_below" = alternate "-";
        "${panes}/equalize_panes" = alternate "=";
        "${panes}/previous_pane".Shortcut = chord "[";
        "${panes}/next_pane" = alternate "]";
        "${panes}/focus_pane_left" = alternate "Left";
        "${panes}/focus_pane_right" = alternate "Right";
        "${panes}/focus_pane_up" = alternate "Up";
        "${panes}/focus_pane_down" = alternate "Down";
        # Both move the nearest same-axis divider. Kwi steps by 5% of its
        # enclosing split; unlike Ghostty it has no configurable pixel step.
        "${panes}/resize_pane_left".Shortcut = chord "Shift+Left";
        "${panes}/resize_pane_right".Shortcut = chord "Shift+Right";
        "${panes}/resize_pane_up".Shortcut = chord "Shift+Up";
        "${panes}/resize_pane_down".Shortcut = chord "Shift+Down";
        "${terminal}/select_all".Shortcut = chord "A";
        "${terminal}/copy" = alternate "Y";
        # Kwi has two slots: keep Ctrl+Shift+V and replace Shift+Insert.
        "${terminal}/paste" = alternate "P";
        "${terminal}/reset_terminal" = alternate "R";
      }
      // lib.listToAttrs (map (i: lib.nameValuePair "${tabs}/tab_${toString i}" (alternate (toString i))) (lib.range 1 8));

    # The preset editor writes these files. Merge our command into a regular
    # file rather than linking it to the Nix store. `kwi -e` still overrides it.
    dataFile.${preset} = {
      General = {
        Format = "KwiLaunchPreset";
        Version = 1;
        Name = "Fish (dotfiles login)";
      };
      Launch.Command = "${lib.getExe pkgs.fish},--login";
    };
  };
}
