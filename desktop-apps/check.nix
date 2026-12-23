# Verify native desktop applications stay scoped to NixOS profiles without
# Flatpak and do not leak onto generic-Linux or Flatpak-managed profiles.
{
  homes,
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  expectedApps = [
    "audacity"
    "bazecor"
    "firefox"
    "firefox-nightly-bin"
    "libreoffice"
    "oscar"
    "qview"
    "signal-desktop"
    "thunderbird"
    "transmission"
    "ungoogled-chromium"
    "vlc"
    "zoom"
  ];
  problemsFor = name: home: let
    p = home.config.dotfiles.profile;
    wantNative = p.isNixOS && !p.hasFlatpak;
    installed = map lib.getName home.config.home.packages;
    missing = lib.filter (app: !(lib.elem app installed)) expectedApps;
    leaked = lib.filter (app: lib.elem app installed) expectedApps;
    hasMimeHook = builtins.hasAttr "registerNativeDesktopMimeDefaults" home.config.home.activation;
    nativeHostManifests = [
      ".mozilla/native-messaging-hosts/org.kde.plasma.browser_integration.json"
      ".mozilla/native-messaging-hosts/mozillavpn.json"
    ];
    missingManifests = lib.filter (f: !(builtins.hasAttr f home.config.home.file)) nativeHostManifests;
    leakedManifests = lib.filter (f: builtins.hasAttr f home.config.home.file) nativeHostManifests;
  in
    if wantNative
    then
      map (app: "${name}: missing native desktop app ${app}") missing
      ++ map (f: "${name}: missing native messaging manifest ${f}") missingManifests
      ++ lib.optional (!hasMimeHook) "${name}: missing registerNativeDesktopMimeDefaults activation hook"
    else
      map (app: "${name}: native desktop app ${app} leaked onto non-native profile") leaked
      ++ map (f: "${name}: native messaging manifest ${f} leaked onto non-native profile") leakedManifests
      ++ lib.optional hasMimeHook "${name}: registerNativeDesktopMimeDefaults leaked onto non-native profile";
  problems = lib.concatLists (lib.mapAttrsToList problemsFor homes);
  nativeHomes = lib.filterAttrs (_: home: home.config.dotfiles.profile.isNixOS && !home.config.dotfiles.profile.hasFlatpak) homes;
  # Confirm every HM-owned handler referenced by MIME defaults actually ships
  # its .desktop file in the installed package (Okular comes from NixOS).
  hmDesktopChecksFor = name: home: let
    pkgByName = pkgName:
      lib.findFirst
      (p: lib.getName p == pkgName)
      (throw "desktop-apps/check.nix: ${name} missing package ${pkgName}")
      home.config.home.packages;
    expectedDesktops = [
      {
        pkg = pkgByName "firefox-nightly-bin";
        id = "firefox-nightly.desktop";
      }
      {
        pkg = pkgByName "thunderbird";
        id = "thunderbird.desktop";
      }
      {
        pkg = pkgByName "qview";
        id = "com.interversehq.qView.desktop";
      }
      {
        pkg = pkgByName "vlc";
        id = "vlc.desktop";
      }
      {
        pkg = home.config.programs.neovim.finalPackage;
        id = "org.neovim.nvim.desktop";
      }
      {
        pkg = home.config.programs.ghostty.package;
        id = "com.mitchellh.ghostty.desktop";
      }
      {
        pkg = pkgByName "zoom";
        id = "Zoom.desktop";
      }
    ];
  in
    lib.concatMapStringsSep "\n" (
      entry: let
        path = "${entry.pkg}/share/applications/${entry.id}";
      in ''test -f ${lib.escapeShellArg path} || { echo ${lib.escapeShellArg "missing desktop entry: ${path}"} >&2; exit 1; }''
    )
    expectedDesktops;
  mimeTestFor = name: home: ''
    ${hmDesktopChecksFor name home}
    zoom_pkg=${lib.escapeShellArg (lib.findFirst
      (p: lib.getName p == "zoom")
      (throw "desktop-apps/check.nix: ${name} missing zoom")
      home.config.home.packages)}
    grep -q "QT_QPA_PLATFORM" "$zoom_pkg/bin/zoom"
    grep -q "QT_IM_MODULE" "$zoom_pkg/bin/zoom"
    grep -q "xwayland=false" "$zoom_pkg/bin/zoom"
    # Stub kbuildsycoca6 so the Plasma 6 xdg-mime branch runs offline cleanly.
    mkdir -p "$TMPDIR/kde-bin"
    printf '#!/bin/sh\nexit 0\n' >"$TMPDIR/kde-bin/kbuildsycoca6"
    chmod +x "$TMPDIR/kde-bin/kbuildsycoca6"
    for mode in headless kde; do
      (
        export HOME="$TMPDIR/home-${name}-$mode"
        export XDG_CONFIG_HOME="$HOME/.config"
        export XDG_DATA_HOME="$HOME/.local/share"
        export DRY_RUN_CMD=""
        if [ "$mode" = "kde" ]; then
          export XDG_CURRENT_DESKTOP="KDE"
          export KDE_SESSION_VERSION="6"
          export PATH="$TMPDIR/kde-bin:$PATH"
        else
          unset XDG_CURRENT_DESKTOP KDE_SESSION_VERSION
        fi
        mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME/applications"
        printf '%s\n' \
          '[Default Applications]' \
          'x-scheme-handler/org-protocol=emacs-org-protocol.desktop' \
          'application/x-custom=keep.desktop' \
          >"$XDG_CONFIG_HOME/mimeapps.list"
        ${home.config.home.activation.registerNativeDesktopMimeDefaults.data}
        mime_file="$XDG_CONFIG_HOME/mimeapps.list"
        test -f "$mime_file" && test ! -L "$mime_file"
        mime_default() {
          kreadconfig6 --file "$mime_file" --group "Default Applications" --key "$1"
        }
        test "$(mime_default x-scheme-handler/https)" = "firefox-nightly.desktop"
        test "$(mime_default x-scheme-handler/mailto)" = "thunderbird.desktop"
        test "$(mime_default application/pdf)" = "org.kde.okular.desktop"
        test "$(mime_default image/png)" = "com.interversehq.qView.desktop"
        test "$(mime_default video/mp4)" = "vlc.desktop"
        test "$(mime_default text/plain)" = "org.neovim.nvim.desktop"
        test "$(mime_default application/x-terminal-emulator)" = "com.mitchellh.ghostty.desktop"
        test "$(mime_default x-scheme-handler/terminal)" = "com.mitchellh.ghostty.desktop"
        test "$(mime_default x-scheme-handler/org-protocol)" = "emacs-org-protocol.desktop"
        test "$(mime_default application/x-custom)" = "keep.desktop"
      )
    done
  '';
in {
  desktop-apps = mkCheck {
    name = "desktop-apps-check";
    tools = [pkgs.kdePackages.kconfig pkgs.xdg-utils];
    script =
      if problems == []
      then ''
        ${lib.concatStringsSep "\n" (lib.mapAttrsToList mimeTestFor nativeHomes)}
        echo 'desktop-apps contract and MIME defaults hold for: ${lib.concatStringsSep ", " (lib.attrNames homes)}'
      ''
      else ''
        ${lib.concatMapStringsSep "\n" (p: "echo ${lib.escapeShellArg p} >&2") problems}
        exit 1
      '';
  };
}
