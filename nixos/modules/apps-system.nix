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

  programs.gamemode.enable = true;

  programs.steam = {
    enable = true;
    remotePlay.openFirewall = false;
    localNetworkGameTransfers.openFirewall = false;
  };

  # Enables virt-manager and configures dconf autoconnect for qemu:///system.
  programs.virt-manager.enable = true;

  services.mozillavpn.enable = true;

  virtualisation = {
    podman = {
      enable = true;
      defaultNetwork.settings.dns_enabled = true;
    };
    libvirtd = {
      enable = true;
      qemu.swtpm.enable = true;
    };
  };

  # Install `bitwarden-desktop` at the system level so polkit discovers its
  # `com.bitwarden.Bitwarden.policy` action for fingerprint biometric unlock
  # (including browser biometric integration via `desktop_proxy`).
  environment.systemPackages = with pkgs; [
    bitwarden-desktop
    distrobox
  ];
}
