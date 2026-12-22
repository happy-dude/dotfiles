# System-integrated applications and virtualization services that require root
# privileges, 32-bit driver plumbing, udev/polkit rules, or system daemons.
{
  lib,
  pkgs,
  ...
}: {
  # Scoped unfree allowlist for Steam only (Home Manager handles Zoom).
  nixpkgs.config.allowUnfreePredicate = pkg:
    builtins.elem (lib.getName pkg) [
      "steam"
      "steam-original"
      "steam-run"
      "steam-unwrapped"
    ];

  programs.appimage = {
    enable = true;
    binfmt = true;
  };

  programs.steam = {
    enable = true;
    remotePlay.openFirewall = false;
    localNetworkGameTransfers.openFirewall = false;
  };

  services.mozillavpn.enable = true;

  virtualisation = {
    podman = {
      enable = true;
      defaultNetwork.settings.dns_enabled = true;
    };
    libvirtd.enable = true;
  };

  environment.systemPackages = with pkgs; [
    distrobox
    virt-manager
  ];
}
