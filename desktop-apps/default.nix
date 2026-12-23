# Native user-space desktop applications for NixOS profiles without Flatpak.
# System-integrated apps (Steam, Mozilla VPN, Okular) live in NixOS modules.
# Note: Qt apps here follow `nixpkgs-unstable` (matching 26.11's Qt 6.12.1 at
# branch time; move any app to `nixos/modules/desktop-plasma.nix` if future
# unstable Qt updates introduce Plasma 6 plugin ABI skew).
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  inherit (config.dotfiles.profile) hasFlatpak isNixOS;
  useNativeApps = isNixOS && !hasFlatpak;
  system = pkgs.stdenv.hostPlatform.system;
  # Prepare ~/.config/zoomus.conf for native Wayland (or flip it back to
  # xwayland=true when ZOOM_XWAYLAND=1): seed on first launch, edit only
  # writable non-symlink regular files (preserving inode on no-ops), and
  # ignore write failures so config prep never blocks Zoom startup.
  zoomWaylandPrep = pkgs.writeShellScript "zoom-wayland-prep" ''
    set -u
    if [ -z "''${WAYLAND_DISPLAY:-}" ]; then
      exit 0
    fi
    cfg_dir="''${XDG_CONFIG_HOME:-$HOME/.config}"
    cfg="$cfg_dir/zoomus.conf"
    if [ "''${ZOOM_XWAYLAND:-0}" = "1" ]; then
      want="true"
      from="false"
    else
      want="false"
      from="true"
    fi
    if [ ! -e "$cfg" ] && [ ! -L "$cfg" ]; then
      mkdir -p "$cfg_dir" 2>/dev/null || exit 0
      printf '[General]\nxwayland=%s\n' "$want" > "$cfg" 2>/dev/null || true
    elif [ -f "$cfg" ] && [ ! -L "$cfg" ] && [ -w "$cfg" ] \
      && ${pkgs.gnugrep}/bin/grep -q "^xwayland=$from[[:space:]]*$" "$cfg"; then
      ${pkgs.gnused}/bin/sed -i "s/^xwayland=$from[[:space:]]*$/xwayland=$want/" "$cfg" 2>/dev/null || true
    fi
  '';

  # Zoom defaults to XWayland (blurry under fractional scaling) and needs
  # QT_IM_MODULE=fcitx for its bundled Qt6 Fcitx 5 plugin.
  zoomWayland = pkgs.symlinkJoin {
    name = "zoom-${pkgs.zoom-us.version}";
    paths = [pkgs.zoom-us];
    nativeBuildInputs = [pkgs.makeWrapper];
    meta = pkgs.zoom-us.meta;
    passthru.waylandPrep = zoomWaylandPrep;
    postBuild = ''
      # Fail build if upstream switches Zoom.desktop to an absolute store Exec
      # that would bypass this wrapper on menu or zoommtg:// launches.
      ${pkgs.gnugrep}/bin/grep -qx 'Exec=zoom %U' "$out/share/applications/Zoom.desktop"
      for bin in zoom zoom-us; do
        rm "$out/bin/$bin"
        makeWrapper "${pkgs.zoom-us}/bin/$bin" "$out/bin/$bin" \
          --run 'if [ -n "''${WAYLAND_DISPLAY:-}" ]; then
            if [ "''${ZOOM_XWAYLAND:-0}" = "1" ]; then
              export QT_QPA_PLATFORM="''${QT_QPA_PLATFORM:-xcb}"
            else
              export QT_QPA_PLATFORM="''${QT_QPA_PLATFORM:-wayland}"
            fi
            ${zoomWaylandPrep} || true
          fi' \
          --set-default QT_IM_MODULE fcitx
      done
    '';
  };
  # Set default handlers with `xdg-mime` so `~/.config/mimeapps.list` stays a
  # regular file writable by KDE System Settings and `emacs/default.nix`'s
  # `registerOrgProtocol` (`xdg.mimeApps` would symlink it read-only).
  # Declared types are reasserted on every Home Manager switch.

  mimeDefaults = [
    {
      desktop = "firefox-nightly.desktop";
      types = [
        "application/xhtml+xml"
        "text/html"
        "x-scheme-handler/chrome"
        "x-scheme-handler/http"
        "x-scheme-handler/https"
      ];
    }
    {
      desktop = "thunderbird.desktop";
      types = ["x-scheme-handler/mailto"];
    }
    {
      desktop = "org.kde.okular.desktop";
      types = ["application/pdf"];
    }
    {
      desktop = "com.interversehq.qView.desktop";
      types = [
        "image/avif"
        "image/bmp"
        "image/heif"
        "image/jpeg"
        "image/png"
        "image/webp"
      ];
    }
    {
      desktop = "vlc.desktop";
      types = [
        "application/x-matroska"
        "audio/aac"
        "audio/mp4"
        "audio/mpeg"
        "audio/ogg"
        "audio/x-flac"
        "audio/x-wav"
        "video/mp4"
        "video/mpeg"
        "video/ogg"
        "video/quicktime"
        "video/webm"
        "video/x-avi"
        "video/x-flv"
        "video/x-matroska"
        "video/x-msvideo"
      ];
    }
    {
      desktop = "org.neovim.nvim.desktop";
      types = [
        "application/json"
        "application/x-yaml"
        "text/markdown"
        "text/plain"
        "text/x-cmake"
      ];
    }
    {
      desktop = "com.mitchellh.ghostty.desktop";
      types = [
        "application/x-terminal-emulator"
        "x-scheme-handler/terminal"
      ];
    }
  ];
  registerMimeCmd = entry: ''
    $DRY_RUN_CMD ${pkgs.xdg-utils}/bin/xdg-mime default \
      ${lib.escapeShellArg entry.desktop} \
      ${lib.escapeShellArgs entry.types}
  '';
in {
  home.packages = lib.optionals useNativeApps (
    (with pkgs; [
      audacity
      bazecor
      firefox
      libreoffice-qt
      oscar
      qview
      signal-desktop
      thunderbird
      transmission_4-qt
      ungoogled-chromium
      vlc
    ])
    ++ [
      zoomWayland
      inputs.firefox-nightly.packages.${system}.firefox-nightly-bin
    ]
  );

  # Standalone HM Firefox and Firefox Nightly do not search NixOS's
  # `/run/current-system/sw/lib/mozilla/native-messaging-hosts`; link the
  # NixOS-owned manifests into `~/.mozilla/native-messaging-hosts` so Plasma
  # Browser Integration and Mozilla VPN work without duplicating those packages
  # in the Home Manager closure.
  home.file = lib.mkIf useNativeApps {
    ".mozilla/native-messaging-hosts/org.kde.plasma.browser_integration.json".source =
      config.lib.file.mkOutOfStoreSymlink
      "/run/current-system/sw/lib/mozilla/native-messaging-hosts/org.kde.plasma.browser_integration.json";
    ".mozilla/native-messaging-hosts/mozillavpn.json".source =
      config.lib.file.mkOutOfStoreSymlink
      "/run/current-system/sw/lib/mozilla/native-messaging-hosts/mozillavpn.json";
  };

  home.activation.registerNativeDesktopMimeDefaults = lib.mkIf useNativeApps (
    lib.hm.dag.entryAfter ["linkGeneration"] (
      lib.concatMapStringsSep "\n" registerMimeCmd mimeDefaults
    )
  );
}
