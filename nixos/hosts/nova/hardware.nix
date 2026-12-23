# Storage and UEFI boot layout for `nova` (2x 4 TB SN7100 NVMe SSDs).
# Each disk has a 2 GiB FAT32 ESP (`NOVA_ESP0` / `NOVA_ESP1`) and one member
# of the encrypted bcachefs root (`ddad204f-110e-4266-9107-5d5534248c64`), so
# Phase 3 installs without editing this file. `build-vm` overrides both via
# `qemu-vm.nix`.
{
  config,
  lib,
  modulesPath,
  pkgs,
  ...
}: let
  espMountPoints =
    [config.boot.loader.efi.efiSysMountPoint]
    ++ config.boot.lanzaboote.extraEfiSysMountPoints;
in {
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

  # Sign systemd-boot, `\EFI\BOOT\BOOTX64.EFI`, and Unified Kernel Images onto
  # both ESPs so Secure Boot and single-drive failover work regardless of UEFI
  # NVRAM state (`canTouchEfiVariables` stays false; `lzbt` writes both ESPs
  # without mutating host NVRAM). Each generation holds two UKIs (~72 MB each
  # for default + `degraded`, ~144 MB/gen), so 8 generations stays within each
  # 2 GiB FAT32 ESP with headroom for fwupd capsules once GRUB's `kernels/`
  # directory is removed. Skip `measuredBoot` and `autoEnrollKeys` on dual-ESP
  # layouts (Lanzaboote issues #649 and #651).
  boot.loader = {
    efi = {
      canTouchEfiVariables = false;
      efiSysMountPoint = "/boot";
    };
    systemd-boot.enable = lib.mkForce false;
  };

  boot.lanzaboote = {
    enable = true;
    pkiBundle = "/var/lib/sbctl";
    configurationLimit = 8;
    extraEfiSysMountPoints = ["/boot-fallback"];
  };

  environment.systemPackages = [
    pkgs.sbctl
  ];

  fileSystems."/" = {
    device = "UUID=ddad204f-110e-4266-9107-5d5534248c64";
    fsType = "bcachefs";
  };

  # Refuse bootloader updates during normal `switch`/`boot` when either `nofail`
  # ESP is unmounted so `lzbt` cannot silently write into `/` and leave a stale
  # fallback ESP, or when Secure Boot signing keys have not been created yet.
  # The `degraded` specialisation clears `mirroredEspMounted` so single-disk
  # recovery can still run if needed.
  system.preSwitchChecks = {
    mirroredEspMounted = ''
      case "''${2-}" in
        switch|boot)
          for esp in ${lib.escapeShellArgs espMountPoints}; do
            if ! ${pkgs.util-linux}/bin/mountpoint -q "$esp"; then
              echo "Refusing bootloader update: $esp is not mounted (nofail ESP missing)." >&2
              exit 1
            fi
          done
          ;;
      esac
    '';

    lanzabooteKeysPresent = lib.mkIf config.boot.lanzaboote.enable ''
      case "''${2-}" in
        switch|boot)
          if [ ! -f ${lib.escapeShellArg config.boot.lanzaboote.privateKeyFile} ] || [ ! -f ${lib.escapeShellArg config.boot.lanzaboote.publicKeyFile} ]; then
            echo "Refusing Lanzaboote switch: missing Secure Boot signing keys under ${config.boot.lanzaboote.pkiBundle}." >&2
            echo "Restore your enrolled keys there, or create new ones first: sudo nix run --no-update-lock-file ~/dotfiles#nixosConfigurations.nova.pkgs.sbctl -- create-keys" >&2
            exit 1
          fi
          ;;
      esac
    '';
  };

  # Systemd-initrd uses `root=fstab`, which ignores kernel-cmdline `rootflags=`.
  # Provide a boot-menu specialisation for single-disk recovery.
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
