{
  homes,
  lib,
  pkgs,
  self,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  profiles = lib.filterAttrs (_: home: home.config.dotfiles.profile.desktop == "plasma") homes;
  flatpakPath = ".var/app/org.kde.okular/config/okularpartrc";
  check = name: home: let
    inherit (home) config;
    inherit (config.programs.plasma) configFile file overrideConfig;
    hasOkular = lib.any (app: (app.appId or null) == "org.kde.okular") (config.services.flatpak.packages or []);
    okularFiles = [".config/okularpartrc"] ++ lib.optional hasOkular flatpakPath;
    files =
      {
        ".config/arkrc" = configFile.arkrc;
        ".config/baloofilerc" = configFile.baloofilerc;
        ".config/baloofileinformationrc" = configFile.baloofileinformationrc;
        ".config/bluedevilglobalrc" = configFile.bluedevilglobalrc;
        ".config/dolphinrc" = configFile.dolphinrc;
        ".config/emaildefaults" = configFile.emaildefaults;
        ".config/kcminputrc" = configFile.kcminputrc;
        ".config/kdeglobals" = configFile.kdeglobals;
        ".config/KDE/Sonnet.conf" = configFile."KDE/Sonnet.conf";
        ".config/ksmserverrc" = configFile.ksmserverrc;
        ".config/ktrashrc" = configFile.ktrashrc;
        ".config/kwriterc" = configFile.kwriterc;
        ".config/okularpartrc" = configFile.okularpartrc;
        "Downloads/.directory" = file."Downloads/.directory";
      }
      // lib.optionalAttrs hasOkular {${flatpakPath} = file.${flatpakPath};};
    # Independent per-profile expectations (do not mirror module conditionals).
    expectedByProfile = {
      schan = {
        inputMethod = "/usr/share/applications/fcitx5-wayland-launcher.desktop";
        emailClient = "org.mozilla.thunderbird.desktop";
        expectPanels = false;
      };
      "schan@nova" = {
        inputMethod = "/run/current-system/sw/share/applications/fcitx5-wayland-launcher.desktop";
        emailClient = "thunderbird.desktop";
        expectPanels = true;
        kickoffIcon = "nix-snowflake";
        thunderbird = "applications:thunderbird.desktop";
      };
    };
    expected = expectedByProfile.${name} or (throw "plasma/check.nix: add expectations for ${name}");
    inherit (config.programs.plasma) panels;
    kickoffWidget =
      lib.findFirst
      (w: (w.name or null) == "org.kde.plasma.kickoff")
      (throw "plasma/check.nix: ${name} panel missing org.kde.plasma.kickoff")
      (builtins.head panels).widgets;
    iconTasksWidget =
      lib.findFirst
      (w: (w.name or null) == "org.kde.plasma.icontasks")
      (throw "plasma/check.nix: ${name} panel missing org.kde.plasma.icontasks")
      (builtins.head panels).widgets;
    accentScript = config.programs.plasma.startup.startupScript."accent_color";
    inherit (import "${self.inputs.plasma-manager}/lib/writeconfig.nix" {inherit config pkgs;}) writeConfig;
  in
    assert !overrideConfig;
    assert builtins.hasAttr flatpakPath file == hasOkular;
    assert configFile.kwinrc.Wayland.InputMethod.value == expected.inputMethod;
    assert (panels != []) == expected.expectPanels;
    assert (!expected.expectPanels) || (kickoffWidget.config.General.icon or null) == expected.kickoffIcon;
    assert (!expected.expectPanels) || lib.elem expected.thunderbird iconTasksWidget.config.General.launchers;
    assert (!expected.expectPanels) || lib.hasInfix "showPercentage" ((builtins.head panels).extraSettings or "");
    assert accentScript.priority == 2;
    assert accentScript.runAlways == true;
    assert lib.hasInfix "#f86c00" accentScript.text;
    assert (config.programs.plasma.shortcuts.plasmashell."clipboard_action" or null) == "Meta+Ctrl+X"; ''
      (
        mkdir -p ${lib.escapeShellArg name}/.config
        cd ${lib.escapeShellArg name}
        export HOME="$PWD"
        cat > .config/kcminputrc <<'EOF'
      [Libinput][1133][16507][Logitech MX Vertical]
      LeftHanded=true
      ScrollFactor=1

      [Libinput][1452][613][Apple Inc. Magic Trackpad]
      TapToClick=false
      EOF
        for file in ${lib.escapeShellArgs okularFiles}; do
          mkdir -p "$(dirname "$file")"
          cat > "$file" <<'EOF'
      [PageView]
      MouseMode=Browse
      ShowScrollBars=false

      [Custom]
      OtherPreference=keep
      EOF
        done

        ${writeConfig files overrideConfig []}
        input_key() {
          kreadconfig6 --file "$PWD/.config/kcminputrc" --group Libinput \
            --group "$1" --group "$2" --group "$3" --key "$4"
        }
        test "$(input_key 1133 16507 'Logitech MX Vertical' LeftHanded)" = true
        test "$(input_key 1133 16507 'Logitech MX Vertical' ScrollFactor)" = 2
        test "$(input_key 1452 613 'Apple Inc. Magic Trackpad' TapToClick)" = false
        test "$(kreadconfig6 --file "$PWD/.config/arkrc" --group General --key LockSidebar)" = true
        test "$(kreadconfig6 --file "$PWD/.config/arkrc" --group General --key ShowSidebar)" = true
        test "$(kreadconfig6 --file "$PWD/.config/arkrc" --group MainWindow --key StatusBar)" = Disabled
        test "$(kreadconfig6 --file "$PWD/.config/kdeglobals" --group General --key UseSystemBell)" = true
        test "$(kreadconfig6 --file "$PWD/.config/kdeglobals" --group KScreen --key XwaylandClientsScale)" = false
        test "$(kreadconfig6 --file "$PWD/.config/ksmserverrc" --group General --key loginMode)" = emptySession
        test "$(kreadconfig6 --file "$PWD/.config/baloofilerc" --group General --key folders)" = "$HOME"
        test "$(kreadconfig6 --file "$PWD/.config/baloofilerc" --group General --key 'exclude folders')" = "$HOME/sources"
        test "$(kreadconfig6 --file "$PWD/.config/baloofileinformationrc" --group Show --key 'kfileitem#owner')" = true
        test "$(kreadconfig6 --file "$PWD/.config/baloofileinformationrc" --group Show --key 'kfileitem#permissions')" = true
        test "$(kreadconfig6 --file "$PWD/.config/baloofileinformationrc" --group Show --key 'fileName')" = false
        test "$(kreadconfig6 --file "$PWD/.config/emaildefaults" --group PROFILE_Default --key EmailClient)" = ${lib.escapeShellArg expected.emailClient}
        test "$(kreadconfig6 --file "$PWD/.config/KDE/Sonnet.conf" --group General --key defaultLanguage)" = en_US
        test "$(kreadconfig6 --file "$PWD/.config/KDE/Sonnet.conf" --group General --key checkerEnabledByDefault)" = false
        test "$(kreadconfig6 --file "$PWD/.config/kwriterc" --group General --key 'Show Menu Bar')" = false
        test "$(kreadconfig6 --file "$PWD/.config/dolphinrc" --group DetailsMode --key PreviewSize)" = 22
        test "$(kreadconfig6 --file "$PWD/.config/ktrashrc" --group ${lib.escapeShellArg "${config.xdg.dataHome}/Trash"} --key Percent)" = 10
        test "$(kreadconfig6 --file "$PWD/.config/ktrashrc" --group ${lib.escapeShellArg "${config.xdg.dataHome}/Trash"} --key UseSizeLimit)" = true
        test "$(kreadconfig6 --file "$PWD/.config/bluedevilglobalrc" --group General --key launchState)" = enable
        test "$(kreadconfig6 --file "$PWD/Downloads/.directory" --group Dolphin --key GroupedSorting)" = false
        test "$(kreadconfig6 --file "$PWD/Downloads/.directory" --group Dolphin --key SortFoldersFirst)" = true
        test "$(kreadconfig6 --file "$PWD/Downloads/.directory" --group Dolphin --key GroupRole)" = type
        test "$(kreadconfig6 --file "$PWD/Downloads/.directory" --group Dolphin --key SortRole)" = modificationtime
        test "$(kreadconfig6 --file "$PWD/Downloads/.directory" --group Dolphin --key SortOrder)" = 1
        for file in ${lib.escapeShellArgs okularFiles}; do
          okular_key() { kreadconfig6 --file "$PWD/$file" --group "$1" --key "$2"; }
          test "$(okular_key 'Core Performance' MemoryLevel)" = Greedy
          test "$(okular_key 'Core Performance' TextHinting)" = Enabled
          test "$(okular_key 'Main View' ShowLeftPanel)" = false
          test "$(okular_key PageView MouseMode)" = TextSelect
          test "$(okular_key PageView ShowScrollBars)" = false
          test "$(okular_key Custom OtherPreference)" = keep
        done
      )
    '';
  # Exercise both branches of panels.nix directly outside the per-profile loop.
  rawPanelWidgets = args: (builtins.head (import ./panels.nix ({inherit lib;} // args))).widgets;
  rawPanelLaunchers = hasFlatpak:
    (lib.findFirst
      (w: w ? iconTasks)
      (throw "plasma/check.nix: panels.nix missing iconTasks widget")
      (rawPanelWidgets {
        inherit hasFlatpak;
        isNixOS = false;
      })).iconTasks.launchers;
  rawPanelKickoff = isNixOS:
    (lib.findFirst
      (w: w ? kickoff)
      (throw "plasma/check.nix: panels.nix missing kickoff widget")
      (rawPanelWidgets {
        inherit isNixOS;
        hasFlatpak = false;
      })).kickoff;
in
  assert lib.elem "applications:org.mozilla.thunderbird.desktop" (rawPanelLaunchers true);
  assert lib.elem "applications:thunderbird.desktop" (rawPanelLaunchers false);
  assert (rawPanelKickoff true).icon == "nix-snowflake";
  assert !((rawPanelKickoff false) ? icon); {
    plasma-writable-settings = mkCheck {
      name = "plasma-writable-settings";
      tools = [pkgs.kdePackages.kconfig];
      script = lib.concatStringsSep "\n" (lib.mapAttrsToList check profiles);
    };
  }
