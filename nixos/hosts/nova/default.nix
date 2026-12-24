# NixOS 26.11 host configuration for `nova` (ThinkPad P1 Gen 8, 21Q8CTO1WW:
# Core Ultra 7 265H, Intel Arc 140T iGPU, 64 GB LPDDR5X, 2x 4 TB SN7100 NVMe).
{
  lib,
  pkgs,
  ...
}: {
  imports = [
    ./hardware.nix
    ../../modules/apps-system.nix
    ../../modules/chromium.nix
    ../../modules/desktop-plasma.nix
    ../../modules/fedora-defaults.nix
  ];

  networking.hostName = "nova";
  time.timeZone = "America/New_York";
  i18n.defaultLocale = "en_US.UTF-8";

  # Software Colemak for both the ThinkPad keyboard and the Dygma Defy (layer 0
  # emits hardware QWERTY HID codes). earlySetup injects vconsole.conf into
  # systemd initrd so the encrypted bcachefs passphrase prompt uses Colemak.
  services.xserver.xkb = {
    layout = "us";
    variant = "colemak";
  };
  console = {
    useXkbConfig = true;
    earlySetup = true;
  };

  # Latest mainline kernel with NixOS's out-of-tree bcachefs module.
  boot = {
    kernelPackages = pkgs.linuxPackages_latest;
    supportedFilesystems = ["bcachefs"];
  };
  services.bcachefs.autoScrub.enable = true;
  # Offline disk-recovery tools so a single-disk degraded boot can partition,
  # format a replacement ESP, and reconcile bcachefs without a rescue USB.
  environment.systemPackages = with pkgs; [
    dosfstools
    gptfdisk
    keyutils
    parted
  ];

  # ThinkPad P1 Gen 8 hardware: Arc 140T media/compute, SOF + BE201 firmware,
  # Logitech udev rules (for HM Solaar), Dygma Defy udev rules (for Bazecor /
  # AppImage), fingerprint reader, thermald, and Arrow Lake intel-lpmd.
  hardware = {
    enableRedistributableFirmware = true;
    logitech.wireless.enable = true;
    graphics = {
      enable = true;
      enable32Bit = true;
      extraPackages = with pkgs; [
        intel-compute-runtime
        intel-media-driver
        vpl-gpu-rt
      ];
      extraPackages32 = with pkgs.pkgsi686Linux; [
        intel-media-driver
      ];
    };
  };
  services = {
    fprintd.enable = true;
    intel-lpmd.enable = true;
    thermald.enable = true;
    udev.packages = [pkgs.bazecor];
  };

  # Pin UID 1000 to match Fedora Kinoite during migration; set password via
  # `passwd schan` at install time.
  users.users.schan = {
    isNormalUser = true;
    uid = 1000;
    description = "Stanley Chan";
    shell = pkgs.fish;
    extraGroups = [
      "dialout"
      "gamemode"
      "kvm"
      "libvirtd"
      "networkmanager"
      "scanner"
      "video"
      "wheel"
    ];
  };

  # VM variant uses a virtual ext4 root, so turn off bcachefs scrub there and
  # set a VM-only login password (`nixos/check.nix` checks production has none).
  virtualisation.vmVariant = {
    services.bcachefs.autoScrub.enable = lib.mkForce false;
    system.preSwitchChecks = {
      mirroredEspMounted = lib.mkForce "";
      lanzabooteKeysPresent = lib.mkForce "";
    };

    users.users.schan.initialPassword = "nova";
    virtualisation = {
      cores = 4;
      memorySize = 4096;
      graphics = true;
    };
  };

  system.stateVersion = "26.11";
}
