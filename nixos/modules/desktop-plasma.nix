# KDE Plasma 6 Wayland desktop and host-owned Fcitx 5 + Rime input method.
# Pairs with Home Manager's `hostFcitx = true` so NixOS owns the Wayland IM
# daemon and Home Manager owns Rime schemas, Lua scripts, and themes.
{pkgs, ...}: {
  services = {
    desktopManager.plasma6.enable = true;
    displayManager.sddm = {
      enable = true;
      wayland.enable = true;
    };
  };

  i18n.inputMethod = {
    enable = true;
    type = "fcitx5";
    fcitx5 = {
      waylandFrontend = true;
      addons = with pkgs; [
        fcitx5-gtk
        fcitx5-rime
        kdePackages.fcitx5-chinese-addons
      ];
    };
  };

  # Module-managed for Chromium native messaging host registration (installs no
  # browser package), firewall ports (KDE Connect), and kpmcore polkit rules.
  programs = {
    chromium = {
      enable = true;
      enablePlasmaBrowserIntegration = true;
    };
    kdeconnect.enable = true;
    partition-manager.enable = true;
  };

  # Extra KDE tools beyond `plasma6`'s defaults (`okular`, `ark`, `gwenview`,
  # `spectacle`, and `skanpage` come from `plasma6`), plus `gocryptfs` for
  # `plasma-vault`, English spell-check dictionaries for Sonnet/LibreOffice,
  # and `vulkan-tools` for KInfoCenter.
  environment.systemPackages = with pkgs; [
    gocryptfs
    hunspellDicts.en_US
    kdePackages.filelight
    kdePackages.isoimagewriter
    kdePackages.kamera
    kdePackages.kcalc
    kdePackages.kcolorchooser
    kdePackages.krdc
    kdePackages.krfb
    kdePackages.plasma-vault
    vulkan-tools
  ];
}
