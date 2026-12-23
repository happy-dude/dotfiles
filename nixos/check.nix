# Contract checks for NixOS host configurations.
#
# `nix flake check` already evaluates `nixosConfigurations.*.config.system.build.toplevel`;
# this check asserts host/installer contracts directly without re-evaluating
# `build.vm` or `build.isoImage` on every local check (CI evaluates both).
{
  homes,
  lib,
  nixosConfigurations,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  nova = nixosConfigurations.nova;
  cfg = nova.config;
  installerCfg = nixosConfigurations.nova-installer.config;
  hmProfileKey = "schan@${cfg.networking.hostName}";
  hasHmProfile = builtins.hasAttr hmProfileKey homes;
  novaHome =
    if hasHmProfile
    then homes.${hmProfileKey}.config
    else null;
  hasPkg = name: list: lib.any (p: (p.pname or (lib.getName p)) == name) list;
  lanzabooteEspPaths = [cfg.boot.loader.efi.efiSysMountPoint] ++ cfg.boot.lanzaboote.extraEfiSysMountPoints;
  bootHasNofail = lib.elem "nofail" (cfg.fileSystems."/boot".options or []);
  fallbackHasNofail = lib.elem "nofail" (cfg.fileSystems."/boot-fallback".options or []);
  degradedCfg = cfg.specialisation.degraded.configuration;
  degradedRootOpts = degradedCfg.fileSystems."/".options or [];
  hasUnlockService = builtins.hasAttr "unlock-bcachefs--" (cfg.boot.initrd.systemd.services or {});
  fcitxAddons = cfg.i18n.inputMethod.fcitx5.addons or [];
  hasFcitxRime = hasPkg "fcitx5-rime" fcitxAddons;
  hasChineseAddons = hasPkg "fcitx5-chinese-addons" fcitxAddons;
  schanGroups = cfg.users.users.schan.extraGroups or [];
  requiredGroups = [
    "dialout"
    "gamemode"
    "kvm"
    "libvirtd"
    "networkmanager"
    "wheel"
  ];
  missingGroups = lib.filter (g: !(lib.elem g schanGroups)) requiredGroups;
  # Verify the install runbook formats the exact root UUID and ESP labels that
  # hardware.nix mounts, derived from cfg.fileSystems rather than duplicated.
  runbookText = builtins.readFile ../docs/nixos-nova-install.md;
  rootUuid = lib.removePrefix "UUID=" cfg.fileSystems."/".device;
  esp0Label = lib.removePrefix "/dev/disk/by-label/" cfg.fileSystems."/boot".device;
  esp1Label = lib.removePrefix "/dev/disk/by-label/" cfg.fileSystems."/boot-fallback".device;
  espGuardText = cfg.system.preSwitchChecks.mirroredEspMounted or "";
  degradedEspGuard = degradedCfg.system.preSwitchChecks.mirroredEspMounted or "";
  keysGuardText = cfg.system.preSwitchChecks.lanzabooteKeysPresent or "";
  buildDirSetting = cfg.nix.settings.build-dir or null;
  resolvedMdns = (cfg.services.resolved.settings.Resolve or {}).MulticastDNS or null;
  problems =
    lib.optional (lib.attrNames nixosConfigurations != ["nova" "nova-installer"])
    "nixosConfigurations changed (${lib.concatStringsSep ", " (lib.attrNames nixosConfigurations)}) — update nixos/check.nix"
    ++ lib.optional (!hasHmProfile)
    "nova: missing matching Home Manager profile homeConfigurations.\"${hmProfileKey}\""
    ++ lib.optional (cfg.users.users.schan.uid != 1000)
    "nova: users.users.schan.uid must remain 1000 to match Kinoite migration ownership"
    ++ lib.optional ((cfg.users.users.schan.initialPassword or null) != null)
    "nova: production schan user must not carry an initialPassword"
    ++ lib.optional (lib.elem "@wheel" (cfg.nix.settings.trusted-users or []))
    "nova: nix.settings.trusted-users must not grant @wheel blanket daemon root trust"
    ++ lib.optional (buildDirSetting == "/var/tmp" || buildDirSetting == "/tmp")
    "nova: nix.settings.build-dir must not point at world-writable ${toString buildDirSetting}"
    ++ lib.optional (!(lib.hasPrefix "UUID=" cfg.fileSystems."/".device) || !(lib.hasInfix "--uuid=${rootUuid}" runbookText))
    "nova: docs/nixos-nova-install.md must format / with hardware.nix's root UUID (${rootUuid})"
    ++ lib.optional (!(lib.hasInfix "-n ${esp0Label}" runbookText) || !(lib.hasInfix "-n ${esp1Label}" runbookText))
    "nova: docs/nixos-nova-install.md must label ESPs to match hardware.nix (${esp0Label}, ${esp1Label})"
    ++ lib.optional (!(cfg.boot.supportedFilesystems.bcachefs or false))
    "nova: bcachefs must be in boot.supportedFilesystems"
    ++ lib.optional (!hasUnlockService)
    "nova: initrd must generate unlock-bcachefs-- service for encrypted root"
    ++ lib.optional (!(lib.elem "degraded=very" degradedRootOpts))
    "nova: specialisation.degraded must mount / with degraded=very"
    ++ lib.optional (!cfg.boot.lanzaboote.enable || cfg.boot.loader.grub.enable || cfg.boot.loader.systemd-boot.enable || cfg.boot.loader.efi.canTouchEfiVariables)
    "nova: bootloader must use Lanzaboote with grub, plain systemd-boot, and canTouchEfiVariables disabled"
    ++ lib.optional (lanzabooteEspPaths != ["/boot" "/boot-fallback"])
    "nova: lanzaboote ESP mount points must target exactly [/boot /boot-fallback], got [${lib.concatStringsSep " " lanzabooteEspPaths}]"
    ++ lib.optional (cfg.boot.lanzaboote.pkiBundle != "/var/lib/sbctl" || cfg.boot.lanzaboote.configurationLimit == null || cfg.boot.lanzaboote.configurationLimit > 8)
    "nova: lanzaboote must use /var/lib/sbctl and configurationLimit <= 8 to fit 2 GiB ESPs with dual UKIs"
    ++ lib.optional (cfg.boot.lanzaboote.measuredBoot.enable || cfg.boot.lanzaboote.autoEnrollKeys.enable)
    "nova: lanzaboote measuredBoot and autoEnrollKeys must stay disabled on dual-ESP layout"
    ++ lib.optional (!(lib.hasInfix cfg.boot.lanzaboote.privateKeyFile keysGuardText && lib.hasInfix cfg.boot.lanzaboote.publicKeyFile keysGuardText))
    "nova: system.preSwitchChecks.lanzabooteKeysPresent must check both ${cfg.boot.lanzaboote.privateKeyFile} and ${cfg.boot.lanzaboote.publicKeyFile}"
    ++ lib.optional (!(hasPkg "sbctl" cfg.environment.systemPackages))
    "nova: environment.systemPackages must include sbctl for Secure Boot key management"
    ++ lib.optional (!(bootHasNofail && fallbackHasNofail))
    "nova: both /boot and /boot-fallback must include nofail"
    ++ lib.optional (!(lib.hasInfix "mountpoint -q" espGuardText) || degradedEspGuard != "")
    "nova: normal preSwitchChecks must guard mirrored ESP mounts and degraded specialisation must clear it"
    ++ lib.optional (!(lib.elem "thunderbolt" cfg.boot.initrd.availableKernelModules && lib.elem "nvme" cfg.boot.initrd.availableKernelModules))
    "nova: initrd availableKernelModules must include nvme and thunderbolt"
    ++ lib.optional (hasHmProfile && novaHome.dotfiles.profile.hostFcitx && (!cfg.i18n.inputMethod.enable || cfg.i18n.inputMethod.type != "fcitx5" || !cfg.i18n.inputMethod.fcitx5.waylandFrontend || !hasFcitxRime || !hasChineseAddons))
    "nova: ${hmProfileKey} sets hostFcitx = true, so NixOS must own Fcitx 5 Wayland with fcitx5-rime and fcitx5-chinese-addons"
    ++ lib.optional (hasHmProfile && builtins.hasAttr ".mozilla/native-messaging-hosts/org.kde.plasma.browser_integration.json" novaHome.home.file && !(hasPkg "plasma-browser-integration" cfg.environment.systemPackages))
    "nova: ${hmProfileKey} links org.kde.plasma.browser_integration.json, so NixOS must install plasma-browser-integration"
    ++ lib.optional (hasHmProfile && builtins.hasAttr ".mozilla/native-messaging-hosts/mozillavpn.json" novaHome.home.file && !(hasPkg "mozillavpn" cfg.environment.systemPackages))
    "nova: ${hmProfileKey} links mozillavpn.json, so NixOS must install mozillavpn"
    ++ lib.optional (cfg.services.xserver.xkb.layout != "us" || cfg.services.xserver.xkb.variant != "colemak")
    "nova: services.xserver.xkb must configure us(colemak)"
    ++ lib.optional (!cfg.console.useXkbConfig || !cfg.console.earlySetup)
    "nova: console.useXkbConfig and console.earlySetup must be enabled for Colemak initrd unlock"
    ++ lib.optional (!cfg.services.intel-lpmd.enable)
    "nova: services.intel-lpmd must be enabled for Arrow Lake LP E-core scheduling"
    ++ lib.optional (!(hasPkg "bazecor" cfg.services.udev.packages))
    "nova: services.udev.packages must include bazecor for Dygma Defy access"
    ++ lib.optional (!cfg.programs.appimage.enable || !cfg.programs.appimage.binfmt)
    "nova: programs.appimage with binfmt must be enabled for AppImage execution"
    ++ lib.optional (!cfg.programs.ssh.startAgent)
    "nova: programs.ssh.startAgent must be enabled for AddKeysToAgent SSH workflows"
    ++ lib.optional (!cfg.programs.gamemode.enable)
    "nova: programs.gamemode must be enabled for Steam"
    ++ lib.optional (!((cfg.hardware.bluetooth.settings.General or {}).Experimental or false))
    "nova: bluetooth Experimental must be enabled for BT battery"
    ++ lib.optional (!cfg.services.displayManager.plasma-login-manager.enable || cfg.services.displayManager.sddm.enable)
    "nova: display manager must use plasma-login-manager (not sddm)"
    ++ lib.optional (cfg.security.pam.services.login.fprintAuth || !cfg.security.pam.services."kde-fingerprint".fprintAuth || !cfg.security.pam.services.sudo.fprintAuth || !cfg.security.pam.services."polkit-1".fprintAuth)
    "nova: PAM must keep login.fprintAuth disabled (so plasmalogin unlocks KWallet) while kde-fingerprint, sudo, and polkit-1 keep fprintAuth enabled"
    ++ lib.optional ((cfg.environment.sessionVariables.NIXOS_OZONE_WL or null) != "1" || (cfg.environment.sessionVariables.ELECTRON_OZONE_PLATFORM_HINT or null) != "auto")
    "nova: environment.sessionVariables must set NIXOS_OZONE_WL=1 and ELECTRON_OZONE_PLATFORM_HINT=auto for native Wayland Chromium/Electron"
    ++ lib.optional (!(hasPkg "intel-media-driver" cfg.hardware.graphics.extraPackages32))
    "nova: hardware.graphics.extraPackages32 must include intel-media-driver for 32-bit Steam/Wine VA-API"
    ++ lib.optional (!cfg.services.smartd.enable)
    "nova: services.smartd must be enabled alongside kdePackages.plasma-disks"
    ++ lib.optional cfg.programs.kde-pim.enable
    "nova: programs.kde-pim must be disabled (Thunderbird and aerc own mail)"
    ++ lib.optional (hasPkg "elisa" cfg.environment.systemPackages)
    "nova: elisa must be excluded from environment.systemPackages"
    ++ lib.optional (!cfg.programs.virt-manager.enable || !cfg.virtualisation.libvirtd.qemu.swtpm.enable)
    "nova: programs.virt-manager and libvirtd.qemu.swtpm must be enabled"
    ++ lib.optional (!cfg.users.users.schan.autoSubUidGidRange)
    "nova: users.users.schan.autoSubUidGidRange must be enabled for rootless podman/distrobox"
    ++ lib.optional (!(cfg.programs.chromium.enable && cfg.programs.chromium.enablePlasmaBrowserIntegration && cfg.environment.etc ? "chromium/native-messaging-hosts/org.kde.plasma.browser_integration.json"))
    "nova: programs.chromium.enablePlasmaBrowserIntegration must install Chromium's Plasma native messaging manifest"
    ++ lib.concatMap (
      plugin:
        lib.optional (!(hasPkg plugin cfg.networking.networkmanager.plugins))
        "nova: networking.networkmanager.plugins must include ${plugin}"
    ) ["NetworkManager-openconnect" "NetworkManager-openvpn"]
    ++ lib.optional (hasHmProfile && novaHome.dotfiles.profile.hasSolaar && !cfg.hardware.logitech.wireless.enable)
    "nova: ${hmProfileKey} sets hasSolaar = true, so NixOS must enable hardware.logitech.wireless udev rules"
    ++ lib.optional (cfg.services.avahi.enable && cfg.services.resolved.enable && resolvedMdns != false)
    "nova: services.resolved must set MulticastDNS = false while Avahi owns mDNS"
    ++ lib.optional (!(hasPkg "okular" cfg.environment.systemPackages))
    "nova: environment.systemPackages must include okular (referenced by desktop-apps MIME defaults)"
    ++ lib.optional (!(hasPkg "krdc" cfg.environment.systemPackages && hasPkg "krfb" cfg.environment.systemPackages))
    "nova: environment.systemPackages must include krdc and krfb for VNC/RDP remote desktop"
    ++ lib.optional (!(hasPkg "nixos-icons" cfg.environment.systemPackages))
    "nova: environment.systemPackages must include nixos-icons for the nix-snowflake Kickoff icon"
    ++ lib.optional (!(hasPkg "plasma-vault" cfg.environment.systemPackages && hasPkg "gocryptfs" cfg.environment.systemPackages))
    "nova: environment.systemPackages must include gocryptfs alongside plasma-vault"
    ++ lib.concatMap (
      pkg:
        lib.optional (!(hasPkg pkg cfg.environment.systemPackages))
        "nova: environment.systemPackages must include ${pkg}"
    ) [
      "bind"
      "ddcutil"
      "exfatprogs"
      "file"
      "lsof"
      "poppler-utils"
      "smartmontools"
      "unzip"
      "wget"
      "zip"
      "hunspell-dict-en-us-wordlist"
      "kcharselect"
      "kdialog"
      "kfind"
      "kio-zeroconf"
      "libcanberra"
      "libva-utils"
      "ntfs3g"
      "plasma-disks"
      "vulkan-tools"
    ]
    ++ lib.optional (missingGroups != [])
    "nova: user schan missing required groups: ${lib.concatStringsSep ", " missingGroups}"
    ++ lib.concatMap (
      tool:
        lib.optional (!(hasPkg tool cfg.environment.systemPackages))
        "nova: environment.systemPackages must include ${tool} for offline degraded-boot recovery"
    ) ["dosfstools" "gptfdisk" "keyutils" "parted"]
    ++ lib.optional (!(installerCfg.boot.supportedFilesystems.bcachefs or false))
    "nova-installer: bcachefs must be in boot.supportedFilesystems"
    ++ lib.optional (!(hasPkg "bcachefs-tools" installerCfg.environment.systemPackages))
    "nova-installer: environment.systemPackages must include bcachefs-tools"
    ++ lib.concatMap (
      tool:
        lib.optional (!(hasPkg tool installerCfg.environment.systemPackages))
        "nova-installer: environment.systemPackages must include ${tool}"
    ) ["dosfstools" "git" "gptfdisk" "keyutils" "parted" "sbctl"];
in {
  nixos-nova = mkCheck {
    name = "nixos-nova-contracts";
    script =
      if problems == []
      then ''
        echo 'nixos-nova contracts hold (nova, nova-installer)'
      ''

      else ''
        ${lib.concatMapStringsSep "\n" (p: "echo ${lib.escapeShellArg p} >&2") problems}
        exit 1
      '';
  };
}
