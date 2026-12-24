# Verify native desktop applications stay scoped to NixOS profiles and do not
# leak onto generic-Linux profiles.
{
  homes,
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  expectedApps = [
    "audacity"
    "bazecor"
    "bitwarden-cli"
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
    wantNative = p.isNixOS;
    installed = map lib.getName home.config.home.packages;
    missing = lib.filter (app: !(lib.elem app installed)) expectedApps;
    leaked = lib.filter (app: lib.elem app installed) expectedApps;
    hasMimePreflight = builtins.hasAttr "checkNativeDesktopMimeHandlers" home.config.home.activation;
    hasMimeHook = builtins.hasAttr "registerNativeDesktopMimeDefaults" home.config.home.activation;
    chromiumCfg = home.config.programs.chromium;
    chromiumDir = "${home.config.xdg.configHome}/chromium";
    cwsExtFile = "${chromiumDir}/External Extensions/ocaahdebbfolfmndjeplogmgcagdmblk.json";
    homeFiles = home.config.home.file;
    cwsJson =
      if builtins.hasAttr cwsExtFile homeFiles
      then builtins.fromJSON (builtins.unsafeDiscardStringContext (homeFiles.${cwsExtFile}.text or "{}"))
      else {};
    hasValidCwsExt =
      builtins.hasAttr cwsExtFile homeFiles
      && (cwsJson.external_version or null) == "1.5.5.4"
      && lib.hasSuffix "Chromium.Web.Store.crx" (cwsJson.external_crx or "");
    hasEnUsDict = lib.any (f: lib.hasPrefix "${chromiumDir}/Dictionaries/en-US" f) (builtins.attrNames homeFiles);
    hasChromiumNmhFile = lib.any (f: f == "${chromiumDir}/NativeMessagingHosts" || lib.hasPrefix "${chromiumDir}/NativeMessagingHosts/" f) (builtins.attrNames homeFiles);
    hasCrxPromptArg = lib.elem "--extension-mime-request-handling=always-prompt-for-install" chromiumCfg.commandLineArgs;
    nativeHostManifests = [
      ".mozilla/native-messaging-hosts/org.kde.plasma.browser_integration.json"
      ".mozilla/native-messaging-hosts/mozillavpn.json"
    ];
    missingManifests = lib.filter (f: !(builtins.hasAttr f homeFiles)) nativeHostManifests;
    leakedManifests = lib.filter (f: builtins.hasAttr f homeFiles) nativeHostManifests;
  in
    if wantNative
    then
      map (app: "${name}: missing native desktop app ${app}") missing
      ++ map (f: "${name}: missing native messaging manifest ${f}") missingManifests
      ++ lib.optional (!hasMimePreflight) "${name}: missing checkNativeDesktopMimeHandlers preflight hook"
      ++ lib.optional (!hasMimeHook) "${name}: missing registerNativeDesktopMimeDefaults activation hook"
      ++ lib.optional (!chromiumCfg.enable) "${name}: programs.chromium must be enabled"
      ++ lib.optional (chromiumCfg.package == null || lib.getName chromiumCfg.package != "ungoogled-chromium") "${name}: programs.chromium.package must be ungoogled-chromium"
      ++ lib.optional (lib.length chromiumCfg.extensions != 1 || !hasValidCwsExt) "${name}: programs.chromium must pin only chromium-web-store v1.5.5.4 via external_crx"
      ++ lib.optional (!hasEnUsDict) "${name}: programs.chromium must install the en_US hunspell dictionary"
      ++ lib.optional (!hasCrxPromptArg) "${name}: programs.chromium must pass --extension-mime-request-handling=always-prompt-for-install"
      ++ lib.optional (chromiumCfg.nativeMessagingHosts != [] || hasChromiumNmhFile) "${name}: Home Manager must leave ~/.config/chromium/NativeMessagingHosts unmanaged (NixOS owns Plasma integration; Bitwarden Desktop writes its own manifest)"
    else
      map (app: "${name}: native desktop app ${app} leaked onto non-native profile") leaked
      ++ map (f: "${name}: native messaging manifest ${f} leaked onto non-native profile") leakedManifests
      ++ lib.optional hasMimePreflight "${name}: checkNativeDesktopMimeHandlers leaked onto non-native profile"
      ++ lib.optional hasMimeHook "${name}: registerNativeDesktopMimeDefaults leaked onto non-native profile"
      ++ lib.optional (chromiumCfg.enable || hasValidCwsExt) "${name}: programs.chromium leaked onto non-native profile";
  problems = lib.concatLists (lib.mapAttrsToList problemsFor homes);
  nativeHomes = lib.filterAttrs (_: home: home.config.dotfiles.profile.isNixOS) homes;
  # Test MIME activation (including its `.desktop` existence guard) and Zoom's
  # Wayland prep script without realizing multi-gigabyte GUI closures (`vlc`,
  # `firefox-nightly`, `zoom-us`, etc.) during `nix flake check`. Zoom's own
  # `postBuild` asserts `Exec=zoom %U` whenever `zoomWayland` builds, and
  # `registerNativeDesktopMimeDefaults` verifies every declared `.desktop` ID
  # against `$newGenPath/home-path/share/applications` (or `/run/current-system`)
  # on live activation.
  mimeTestFor = name: home: ''
    zoom_prep=${lib.escapeShellArg
      (lib.findFirst
        (p: lib.getName p == "zoom")
        (throw "desktop-apps/check.nix: ${name} missing zoom")
        home.config.home.packages).passthru.waylandPrep}

    zoom_cfg_root="$TMPDIR/zoom-prep-${name}"
    mkdir -p "$zoom_cfg_root"
    # 1. Missing config seeds xwayland=false under Wayland.
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/seed" "$zoom_prep"
    grep -qx 'xwayland=false' "$zoom_cfg_root/seed/zoomus.conf"
    # 2. Existing xwayland=true (with trailing space) flips to false.
    mkdir -p "$zoom_cfg_root/flip"
    printf '[General]\nxwayland=true \nother=1\n' > "$zoom_cfg_root/flip/zoomus.conf"
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/flip" "$zoom_prep"
    grep -qx 'xwayland=false' "$zoom_cfg_root/flip/zoomus.conf"
    grep -qx 'other=1' "$zoom_cfg_root/flip/zoomus.conf"
    # 3. Already-false config is a no-op (preserves inode).
    inode_before=$(stat -c '%i' "$zoom_cfg_root/flip/zoomus.conf")
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/flip" "$zoom_prep"
    test "$(stat -c '%i' "$zoom_cfg_root/flip/zoomus.conf")" = "$inode_before"
    # 4. Symmetric ZOOM_XWAYLAND=1 opt-out flips xwayland=false back to true.
    ZOOM_XWAYLAND=1 WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/flip" "$zoom_prep"
    grep -qx 'xwayland=true' "$zoom_cfg_root/flip/zoomus.conf"
    # 5. Dangling symlink is left untouched and its missing target is not created.
    mkdir -p "$zoom_cfg_root/symlink"
    ln -s "$zoom_cfg_root/symlink/missing-target" "$zoom_cfg_root/symlink/zoomus.conf"
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/symlink" "$zoom_prep"
    test -L "$zoom_cfg_root/symlink/zoomus.conf"
    test ! -e "$zoom_cfg_root/symlink/missing-target"
    # 6. Unset WAYLAND_DISPLAY does not seed or touch config.
    WAYLAND_DISPLAY="" XDG_CONFIG_HOME="$zoom_cfg_root/nowayland" "$zoom_prep"
    test ! -e "$zoom_cfg_root/nowayland/zoomus.conf"
    # 7. Read-only zoomus.conf exits 0 without blocking Zoom launch.
    mkdir -p "$zoom_cfg_root/readonly"
    printf '[General]\nxwayland=true\n' > "$zoom_cfg_root/readonly/zoomus.conf"
    chmod 444 "$zoom_cfg_root/readonly/zoomus.conf"
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/readonly" "$zoom_prep"
    grep -qx 'xwayland=true' "$zoom_cfg_root/readonly/zoomus.conf"
    chmod 644 "$zoom_cfg_root/readonly/zoomus.conf"
    # 8. Existing [General] without xwayland inserts xwayland=false under
    #    [General] without altering a same-named key in another section.
    mkdir -p "$zoom_cfg_root/insert"
    printf '[General]\nfoo=bar\n\n[Other]\nxwayland=true\n' > "$zoom_cfg_root/insert/zoomus.conf"
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/insert" "$zoom_prep"
    test "$(kreadconfig6 --file "$zoom_cfg_root/insert/zoomus.conf" --group General --key xwayland)" = "false"
    test "$(kreadconfig6 --file "$zoom_cfg_root/insert/zoomus.conf" --group General --key foo)" = "bar"
    test "$(kreadconfig6 --file "$zoom_cfg_root/insert/zoomus.conf" --group Other --key xwayland)" = "true"
    # 9. Existing config without [General] appends [General] with xwayland=false.
    mkdir -p "$zoom_cfg_root/nogen"
    printf '[Other]\nkeep=1\n' > "$zoom_cfg_root/nogen/zoomus.conf"
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/nogen" "$zoom_prep"
    test "$(kreadconfig6 --file "$zoom_cfg_root/nogen/zoomus.conf" --group General --key xwayland)" = "false"
    test "$(kreadconfig6 --file "$zoom_cfg_root/nogen/zoomus.conf" --group Other --key keep)" = "1"
    # 10. Indented [Other] header ends [General], and duplicate xwayland= lines
    #     in [General] collapse to one without touching [Other].
    mkdir -p "$zoom_cfg_root/indented-dup"
    printf '[General]\nxwayland=true\nxwayland=true\n  [Other]\nxwayland=true\n' > "$zoom_cfg_root/indented-dup/zoomus.conf"
    WAYLAND_DISPLAY=wayland-0 XDG_CONFIG_HOME="$zoom_cfg_root/indented-dup" "$zoom_prep"
    test "$(grep -c '^xwayland=false$' "$zoom_cfg_root/indented-dup/zoomus.conf")" = "1"
    test "$(kreadconfig6 --file "$zoom_cfg_root/indented-dup/zoomus.conf" --group General --key xwayland)" = "false"
    test "$(kreadconfig6 --file "$zoom_cfg_root/indented-dup/zoomus.conf" --group Other --key xwayland)" = "true"
    # 11. Preflight fails closed before link changes when any single declared
    #     .desktop handler is missing (including on dry-run), leaving
    #     mimeapps.list untouched, and passes once all handlers exist.
    (
      export HOME="$TMPDIR/home-${name}-desktop-guard"
      export XDG_CONFIG_HOME="$HOME/.config"
      export XDG_DATA_HOME="$HOME/.local/share"
      export DRY_RUN_CMD="echo"
      export newGenPath="$TMPDIR/fake-gen-${name}"
      mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME/applications" "$newGenPath/home-path/share/applications"
      printf '[Default Applications]\nx-scheme-handler/https=keep.desktop\n' > "$XDG_CONFIG_HOME/mimeapps.list"
      for d in firefox-nightly.desktop thunderbird.desktop org.kde.okular.desktop \
               com.interversehq.qView.desktop vlc.desktop org.neovim.nvim.desktop; do
        : > "$newGenPath/home-path/share/applications/$d"
      done
      if ( ${home.config.home.activation.checkNativeDesktopMimeHandlers.data} ) 2>/dev/null; then
        echo "checkNativeDesktopMimeHandlers passed with missing final .desktop file" >&2
        exit 1
      fi
      grep -qx 'x-scheme-handler/https=keep.desktop' "$XDG_CONFIG_HOME/mimeapps.list"
      : > "$newGenPath/home-path/share/applications/com.mitchellh.ghostty.desktop"
      ${home.config.home.activation.checkNativeDesktopMimeHandlers.data}
    )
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
