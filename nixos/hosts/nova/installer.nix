# Custom NixOS 26.11 live installer ISO for `nova`.
#
# Stock NixOS 26.11 installation ISOs omit the out-of-tree `bcachefs` kernel
# module and `bcachefs-tools`. Build this ISO on an existing Nix host:
#   nix build .#nixosConfigurations.nova-installer.config.system.build.isoImage
{
  modulesPath,
  pkgs,
  ...
}: {
  imports = [
    (modulesPath + "/installer/cd-dvd/installation-cd-minimal-new-kernel-no-zfs.nix")
  ];

  boot.supportedFilesystems = ["bcachefs"];

  # Partitioning, FAT32 formatting, keyring unlock, Secure Boot key creation,
  # and flake checkout tools.
  environment.systemPackages = with pkgs; [
    dosfstools
    git
    gptfdisk
    keyutils
    parted
    sbctl
  ];

  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];
}
