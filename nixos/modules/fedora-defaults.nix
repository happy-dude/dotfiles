# Fedora-parity base OS defaults: networking, audio, power profiles, firmware
# updates, memory responsiveness, and Nix daemon settings.
{pkgs, ...}: {
  networking = {
    networkmanager = {
      enable = true;
      plugins = with pkgs; [
        networkmanager-openconnect
        networkmanager-openvpn
      ];
    };
    firewall.enable = true;
  };

  boot = {
    plymouth.enable = true;
    tmp.useTmpfs = true;
  };

  # PipeWire with 32-bit ALSA support for Steam/Wine.
  security.rtkit.enable = true;
  services.pulseaudio.enable = false;
  services.pipewire = {
    enable = true;
    alsa = {
      enable = true;
      support32Bit = true;
    };
    pulse.enable = true;
  };

  # Avahi owns mDNS (UDP 5353), so disable resolved's mDNS responder.
  services = {
    power-profiles-daemon.enable = true;
    fwupd.enable = true;
    hardware.bolt.enable = true;
    printing.enable = true;
    avahi = {
      enable = true;
      nssmdns4 = true;
      openFirewall = true;
    };
    resolved = {
      enable = true;
      settings.Resolve.MulticastDNS = false;
    };
  };

  # `i2c` enables DDC/CI monitor brightness in PowerDevil; `sane` pulls
  # `skanpage` through `plasma6.nix`.
  hardware = {
    bluetooth = {
      enable = true;
      powerOnBoot = true;
      settings.General.Experimental = true;
    };
    i2c.enable = true;
    sane = {
      enable = true;
      extraBackends = [pkgs.sane-airscan];
    };
  };

  zramSwap.enable = true;
  systemd.oomd = {
    enable = true;
    enableRootSlice = true;
    enableSystemSlice = true;
    enableUserSlices = true;
  };

  programs = {
    fish.enable = true;
    nix-ld.enable = true;
    ssh.startAgent = true;
  };

  # Nix 2.30+ defaults `build-dir` to `/nix/var/nix/builds` (on disk, off tmpfs
  # `/tmp`, and root-owned); leave it unset rather than pointing at `/var/tmp`.
  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      auto-optimise-store = true;
    };

    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 30d";
    };
  };

  environment.systemPackages = with pkgs; [
    bcachefs-tools
    ddcutil
    dnsutils
    efibootmgr
    exfatprogs
    file
    git
    libva-utils
    lsof
    ntfs3g
    nvme-cli
    pciutils
    poppler-utils
    smartmontools
    unzip
    usbutils
    vim
    wget
    zip
  ];
}
