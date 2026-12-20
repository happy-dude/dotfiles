{
  homes,
  lib,
  pkgs,
  self,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  check = name: home: let
    inherit (home) config;
    inherit (config.programs.plasma) configFile dataFile overrideConfig;
    inherit (import "${self.inputs.plasma-manager}/lib/writeconfig.nix" {inherit config pkgs;}) writeConfig;
    preset = "kwi/presets/dotfiles-fish-login.preset";
    scheme = "kwi/color-schemes/stock/DotfilesGruvboxDark.colorscheme";
    ghostty = config.programs.ghostty.settings;
    files = {
      "config/kwiterminalrc" = configFile.kwiterminalrc;
      "config/kwirc" = configFile.kwirc;
      "data/${preset}" = dataFile.${preset};
    };
  in
    assert !overrideConfig; ''
      (
        mkdir -p "$out/${name}"; cd "$out/${name}"
        mkdir -p config data/kwi/presets data/kwi/color-schemes/stock
        printf '[Appearance]\nFontFamily=Wrong Font\n[Terminal]\nSilenceSeconds=29\n' >config/kwiterminalrc
        printf '[Shortcuts][org.kde.kwi.tabs][new_window]\nShortcut=F12\n' >config/kwirc
        printf '[Launch]\nEnvironment=KWI_PRESET_MARKER=keep\n' >data/${preset}
        ${writeConfig files overrideConfig []}
        get() { kreadconfig6 --file "$PWD/$1" --group "$2" --key "$3"; }
        test "$(get config/kwiterminalrc Appearance FontFamily)" = ${lib.escapeShellArg (lib.head (lib.toList ghostty.font-family))}
        test "$(get config/kwiterminalrc Appearance FontPointSize)" = ${lib.escapeShellArg (toString (lib.last (lib.toList ghostty.font-size)))}
        test "$(get config/kwiterminalrc Appearance UseSystemFont)" = false
        test "$(get config/kwiterminalrc Appearance AutoHideTabBar)" = false
        test "$(get config/kwiterminalrc Appearance TabBarPosition)" = Top
        test "$(get config/kwiterminalrc Appearance ShowPaneHeaders)" = false
        test "$(get config/kwiterminalrc Appearance ColorScheme)" = 'konsole:DotfilesGruvboxDark.colorscheme'
        test "$(get config/kwiterminalrc Behavior ConfirmMultilinePaste)" = false
        test "$(get config/kwiterminalrc Terminal SilenceSeconds)" = 29
        test "$(get config/kwiterminalrc Presets DefaultPreset)" = ${lib.escapeShellArg "file://${config.xdg.dataHome}/${preset}"}
        test "$(get data/${preset} Launch Command)" = '${lib.getExe pkgs.fish},--login'
        test "$(get data/${preset} Launch Environment)" = 'KWI_PRESET_MARKER=keep'
        test "$(kreadconfig6 --file "$PWD/config/kwirc" --group Shortcuts --group org.kde.kwi.tabs --group new_window --key Shortcut)" = F12
        ln -s ${config.xdg.dataFile.${scheme}.source} "data/${scheme}"
        ${pkgs.python3.interpreter} ${./check_palette.py} \
          ${lib.escapeShellArg "${pkgs.ghostty}/share/ghostty/themes/${lib.last (lib.toList ghostty.theme)}"} "data/${scheme}"
      )
    '';
in
  mkCheck {
    name = "kwi-preferences";
    tools = [pkgs.kdePackages.kconfig];
    script = lib.concatStringsSep "\n" (lib.mapAttrsToList check homes);
  }
