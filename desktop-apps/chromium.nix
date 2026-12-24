# User-space Ungoogled Chromium configuration for NixOS profiles.
#
# Keep the default profile free of content-blocking or DOM-mutating extensions
# so Ungoogled Chromium remains a clean fallback when a site breaks in Firefox
# Nightly. Pin only `chromium-web-store` from an immutable GitHub release tag:
# Ungoogled Chromium strips Google's CRX updater, while Chrome Web Store URLs
# always redirect to the latest release and would break fixed-output Nix hashes.
#
# Leave `nativeMessagingHosts` empty here: NixOS already registers Plasma
# Browser Integration under `/etc/chromium/native-messaging-hosts/`, so omitting
# user-level native-messaging entries avoids duplicate registration and leaves
# `~/.config/chromium/NativeMessagingHosts/` completely unmanaged for Bitwarden
# Desktop's runtime `com.8bit.bitwarden.json` manifest.
#
# Nixpkgs' Chromium 159 wrapper already injects Wayland and Wayland-IME flags
# when `NIXOS_OZONE_WL=1` and `WAYLAND_DISPLAY` are set, so only the CRX-install
# prompt flag is added here.
{
  config,
  lib,
  pkgs,
  ...
}: let
  useNativeApps = config.dotfiles.profile.isNixOS;
  chromiumWebStoreVersion = "1.5.5.4";
  chromiumWebStoreCrx = pkgs.fetchurl {
    url = "https://github.com/NeverDecaf/chromium-web-store/releases/download/v${chromiumWebStoreVersion}/Chromium.Web.Store.crx";
    hash = "sha256-Y8B1tKJbEa8sU22tGRlG6NlUf5LVtsJXss5BONKZbzI=";
  };
in {
  programs.chromium = lib.mkIf useNativeApps {
    enable = true;
    package = pkgs.ungoogled-chromium;
    dictionaries = [
      pkgs.hunspellDictsChromium.en_US
    ];
    commandLineArgs = [
      "--extension-mime-request-handling=always-prompt-for-install"
    ];
    extensions = [
      {
        id = "ocaahdebbfolfmndjeplogmgcagdmblk";
        crxPath = chromiumWebStoreCrx;
        version = chromiumWebStoreVersion;
      }
    ];
  };
}
