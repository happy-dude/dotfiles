# Storage and UEFI boot layout for `nova` (2x 4 TB SN7100 NVMe SSDs).
# Each disk has a 2 GiB FAT32 ESP (`NOVA_ESP0` / `NOVA_ESP1`) and one member
# of the encrypted bcachefs root (`ddad204f-110e-4266-9107-5d5534248c64`), so
# Phase 3 installs without editing this file. `build-vm` overrides both via
# `qemu-vm.nix`.
{
  lib,
  modulesPath,
  pkgs,
  ...
}: {
  imports = [
    (modulesPath + "/installer/scan/not-detected.nix")
  ];

  # Include `thunderbolt` alongside `nvme` so the disks boot both in the
  # ACASIS enclosure and in the internal M.2 slots.
  boot.initrd.availableKernelModules = [
    "nvme"
    "sd_mod"
    "thunderbolt"
    "usb_storage"
    "xhci_pci"
  ];
  boot.kernelModules = ["kvm-intel"];

  # Mirror GRUB and kernels to both ESPs at `\EFI\BOOT\BOOTX64.EFI` so booting
  # works across the enclosure-to-internal swap and single-drive failure
  # regardless of UEFI NVRAM state. Each generation holds one kernel (~15 MB)
  # plus two initrds (~57 MB each for default + `degraded`, ~128 MB/gen), so
  # 10 generations fits comfortably inside a 2 GiB FAT32 ESP (~1.3 GB max).
  boot.loader = {
    efi.canTouchEfiVariables = false;
    grub = {
      enable = true;
      configurationLimit = 10;
      devices = [];
      efiSupport = true;
      efiInstallAsRemovable = true;
      mirroredBoots = [
        {
          path = "/boot";
          devices = ["nodev"];
        }
        {
          path = "/boot-fallback";
          devices = ["nodev"];
        }
      ];
    };
  };

  fileSystems."/" = {
    device = "UUID=ddad204f-110e-4266-9107-5d5534248c64";
    fsType = "bcachefs";
  };

  # Refuse bootloader updates during normal `switch`/`boot` when either `nofail`
  # ESP is unmounted so `install-grub.pl` cannot silently write into `/` and
  # leave a stale fallback ESP. The `degraded` specialisation clears this check
  # so single-disk recovery can still run if needed.
  system.preSwitchChecks.mirroredEspMounted = ''
    case "''${2-}" in
      switch|boot)
        for esp in /boot /boot-fallback; do
          if ! ${pkgs.util-linux}/bin/mountpoint -q "$esp"; then
            echo "Refusing bootloader update: $esp is not mounted (nofail ESP missing)." >&2
            exit 1
          fi
        done
        ;;
    esac
  '';

  # Systemd-initrd uses `root=fstab`, which ignores kernel-cmdline `rootflags=`.
  # Provide a GRUB specialisation for single-disk recovery.
  specialisation.degraded.configuration = {
    fileSystems."/".options = lib.mkAfter ["degraded=very"];
    system.preSwitchChecks.mirroredEspMounted = lib.mkForce "";
  };

  # `nofail` stops systemd from stalling when one drive dies. Mounting by FAT
  # label lets a replacement ESP come back online without editing this file.
  fileSystems."/boot" = {
    device = "/dev/disk/by-label/NOVA_ESP0";
    fsType = "vfat";
    options = [
      "fmask=0077"
      "dmask=0077"
      "nofail"
    ];
  };

  fileSystems."/boot-fallback" = {
    device = "/dev/disk/by-label/NOVA_ESP1";
    fsType = "vfat";
    options = [
      "fmask=0077"
      "dmask=0077"
      "nofail"
    ];
  };

  hardware.cpu.intel.updateMicrocode = lib.mkDefault true;
}
