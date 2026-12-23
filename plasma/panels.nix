# schan's panel, applied where the profile sets managePlasmaPanels.
# plasma-manager rebuilds plasma-org.kde.plasma.desktop-appletsrc whenever
# this changes, discarding panel edits made in the session.
{
  hasFlatpak,
  isNixOS,
  lib,
}: [
  {
    location = "bottom";
    floating = true;
    hiding = "none";
    lengthMode = "fill";
    height = 36;
    widgets = [
      {
        kickoff =
          {
            compactDisplayStyle = true;
            sortAlphabetically = true;
            favoritesDisplayMode = "list";
            showButtonsFor.custom = [
              "suspend"
              "hibernate"
              "reboot"
              "shutdown"
            ];
            settings.General.highlightNewlyInstalledApps = false;
          }
          // lib.optionalAttrs isNixOS {
            # Two-tone blue NixOS snowflake from pkgs.nixos-icons.
            icon = "nix-snowflake";
          };
      }
      "org.kde.plasma.pager"
      {
        panelSpacer.expanding = true;
      }
      {
        iconTasks = {
          launchers = [
            "preferred://filemanager"
            "applications:org.kde.kwi.desktop"
            "applications:firefox-nightly.desktop"
            (
              if hasFlatpak
              then "applications:org.mozilla.thunderbird.desktop"
              else "applications:thunderbird.desktop"
            )
          ];
          behavior.showTasks.onlyInCurrentDesktop = false;
          settings.General.wheelEnabled = "TaskOnly";
        };
      }
      {
        panelSpacer.expanding = true;
      }
      "org.kde.plasma.marginsseparator"
      {
        systemTray = {
          items = {
            hidden = ["org.kde.plasma.addons.katesessions"];
            shown = [
              "org.kde.plasma.battery"
              "org.kde.plasma.bluetooth"
              "org.kde.plasma.volume"
              "org.kde.plasma.mediacontroller"
              "Fcitx"
              "org.kde.plasma.brightness"
            ];
            # Inert in current plasma-manager (system-tray.nix comments out
            # nested containment configs); re-enable in Battery tray settings
            # after any panel rebuild.
            configs.battery.showPercentage = true;
          };
        };
      }
      {
        digitalClock.font = null;
        digitalClock.settings.Appearance.fontWeight = 400;
      }
      "org.kde.plasma.showdesktop"
    ];
  }
]
