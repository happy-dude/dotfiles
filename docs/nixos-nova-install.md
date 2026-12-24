# Installing NixOS 26.11 (`nova`) on ThinkPad P1 Gen 8

Runbook for installing NixOS 26.11 on `nova` (ThinkPad P1 Gen 8 `21Q8CTO1WW`,
Core Ultra 7 265H, Intel Arc 140T, 64 GB RAM, two 4 TB WD_Black SN7100 SSDs).
The existing 512 GB Fedora Kinoite SSD stays untouched as a cold rollback.

## Layout

| Layer        | Choice                                                                                                                       |
| ------------ | ---------------------------------------------------------------------------------------------------------------------------- |
| Host OS      | NixOS 26.11 (`nixpkgs-nixos`), `nixosConfigurations.nova`                                                                    |
| Installer    | `nixosConfigurations.nova-installer` (custom live ISO with out-of-tree `bcachefs`)                                           |
| Kernel       | `pkgs.linuxPackages_latest` + NixOS `bcachefs` module                                                                        |
| User profile | Standalone Home Manager (`nixpkgs-unstable`), `homeConfigurations.schan`                                                     |
| Storage      | Two 4 TB SN7100s in one `--encrypted` bcachefs pool (`metadata_replicas=2`, `data_replicas=2` default)                       |
| Bootloader   | Two 2 GiB FAT32 ESPs (`/boot`, `/boot-fallback`), Lanzaboote (`systemd-boot` + signed UKIs on both ESPs), `nofail`           |
| Recovery     | `systemd-boot` `degraded` specialisation UKI (adds `degraded=very` to `/` options in initrd fstab)                           |
| Desktop      | Plasma 6 Wayland, `plasma-login-manager`, PipeWire, host Fcitx 5 + HM Rime, `thermald`, `intel-lpmd`, `boltd`, `i2c`, `sane` |
| Apps         | Native NixOS (`steam`, `mozillavpn`, KDE apps) + native HM (`firefox`, `firefox-nightly`, `zoom-us`, etc.)                   |
| Box sync     | Fast `~/org` (`~/org -> ~/box/org`) + hourly disjoint `~/box` (`- /org/`), `box-bisync`                                      |

## Phase 1: Rehearse in QEMU

### 1.1 VM variant

`system.build.vm` swaps `fileSystems` and `boot.loader` for a virtual ext4 root,
disables `bcachefs.autoScrub`, and sets a VM-only login password (`nova`) for
`schan` (production leaves `initialPassword` unset):

```fish
nix fmt .
nix flake check --show-trace --no-update-lock-file
nix build --no-update-lock-file .#nixosConfigurations.nova.config.system.build.vm -o /tmp/nova-vm
/tmp/nova-vm/bin/run-nova-vm
```

### 1.2 Installer ISO and UEFI degraded rehearsal

Stock NixOS 26.11 ISOs omit the out-of-tree `bcachefs` module and tools. Build
`nova-installer` instead:

```fish
nix build --no-update-lock-file \
  .#nixosConfigurations.nova-installer.config.system.build.isoImage \
  -o /tmp/nova-installer
ls -lh /tmp/nova-installer/iso/*.iso
```

`build.vm` skips UEFI, dual-ESP Lanzaboote, and bcachefs initrd unlock. To test
those before touching real drives:

1. Create two sparse images and verify both exist:
   `qemu-img create -f qcow2 disk0.qcow2 32G && qemu-img create -f qcow2 disk1.qcow2 32G`.
2. Boot `/tmp/nova-installer/iso/*.iso` under QEMU + OVMF with both images
   attached via `-device nvme,...`.
3. Run Phase 3.1 and Phase 3.2 (including `sbctl create-keys`) on the virtual
   drives (skip the SN7100 size/model check).
4. Reboot without the ISO, verify `unlock-bcachefs--` and Plasma login, then
   power off cleanly to snapshot a healthy baseline
   (`cp disk0.qcow2 disk0.base.qcow2 && cp disk1.qcow2 disk1.base.qcow2`).
5. Test each single-disk failure from an independent copy of that powered-off
   baseline (never reassemble two disks that booted writable separately):
   - Boot a copy of `disk1.base.qcow2` alone via `\EFI\BOOT\BOOTX64.EFI` into
     the **`degraded`** `systemd-boot` entry, unlock, and confirm `/boot` does
     not stall.
   - Boot a copy of `disk0.base.qcow2` alone the same way.
   - For dead-disk replacement, attach one degraded survivor plus a fresh blank
     32 GiB image (`qemu-img create -f qcow2 replacement.qcow2 32G`).

## Phase 2: Read-only preflight on `worldmind`

Connect the ACASIS Thunderbolt enclosure holding both 4 TB SN7100 SSDs and run
this read-only check in Fish:

```fish
function nova_preflight
  printf '=== User ID ===\n'
  id
  printf '\n=== Block devices ===\n'
  lsblk -o NAME,TRAN,SIZE,LOG-SEC,PHY-SEC,MODEL,SERIAL,FSTYPE,MOUNTPOINT
  ls -la /dev/disk/by-id/ | grep -iE 'nvme|wd|sn7100'; or true
  printf '\n=== Firefox profiles ===\n'
  ls -la ~/.mozilla/firefox ~/.config/mozilla/firefox 2>/dev/null; or true
  ls -la ~/.var/app/org.mozilla.firefox/.mozilla/firefox 2>/dev/null; or true
  printf '\n=== Flatpak data ===\n'
  du -sh ~/.var/app/* 2>/dev/null; or true
  printf '\n=== Box size ===\n'
  rclone size box: --config ~/.config/rclone/rclone.conf; or true
end
nova_preflight
functions -e nova_preflight
```

Confirm `id -u` is `1000` (`nova` pins `uid = 1000` for migration ownership),
and confirm both SN7100 SSDs enumerate with `TRAN=nvme` and `512`-byte logical
sectors (native PCIe NVMe tunneling, not USB-SCSI or 4K bridge emulation). If
your Kinoite UID differs, update `nixos/hosts/nova/default.nix`,
`nixos/check.nix`, and Phase 3.2's `chown` before installing.

Optional firmware check while both SSDs are blank: retail `WD_BLACK SN7100 4TB`
drives are not on LVFS (`fwupdmgr`), but SanDisk's Dashboard catalog
(`https://sddashboarddownloads.sandisk.com/wdDashboard/config/devices/lista_devices.xml`)
publishes `.fluf` updates (for example `7613H0WD` -> `7616H0WD`). Check the
active version in `/sys/class/nvme/nvme*/firmware_rev` and `nvme fw-log`; when
flashing over Thunderbolt, use `nvme fw-download` followed by
`nvme fw-commit --slot=<inactive> --action=3` (live activation without reset,
supported per `nvme id-ctrl`) instead of `nvme reset`, which can drop the PCIe
link over a Titan Ridge bridge. Switch on the ACASIS enclosure fan before
writing large closures.

## Phase 3: Partition, format, and install

Before booting the unsigned `nova-installer` ISO or booting `nova` before Secure
Boot keys are enrolled, press **F1** at power-on and set **Security -> Secure
Boot -> Disabled** (`worldmind`'s BIOS `N4EET27W` ships with Secure Boot
enabled).

Write `nova-installer` from Phase 1.2 to a USB drive (replace `/dev/sdX` with
the verified USB device from `lsblk`) and boot it with the ACASIS enclosure
attached:

```fish
sudo dd if=(echo /tmp/nova-installer/iso/*.iso) of=/dev/sdX bs=4M status=progress oflag=sync
```

Alternatively, install from an existing Linux host without a USB stick by
booting `nixosConfigurations.nova-installer.config.system.build.vm` under KVM
with raw
`-device nvme,serial=NOVA_DISK0/1,logical_block_size=512,physical_block_size=512`
passthrough of only the two SN7100s. Enforce the SN7100 model, serial, size, and
unmounted checks on the host before launching QEMU (inside the guest, QEMU
reports `QEMU NVMe Ctrl`, so match the two guest drives by the assigned
`NOVA_DISK0`/`NOVA_DISK1` `/dev/disk/by-id/` serials instead of `SN7100`).
Because `build.vm` mounts the host `/nix/store` over `virtiofs`, pre-building
`nova` (and optionally `homeConfigurations.schan` plus flake inputs) and loading
its closure DB with `nix-store --load-db` lets `nixos-install --system` and
`nix copy --no-check-sigs --to /mnt` copy locally without downloading.

### 3.1 Partition, format, and mount

Replace `DISK0` and `DISK1` with the two SN7100 `/dev/disk/by-id/` paths (not
the 512 GB Kinoite disk). The script exits before touching either disk if any
check fails:

```bash
sudo bash -euo pipefail -c '
DISK0="/dev/disk/by-id/nvme-REPLACE_ME_0"
DISK1="/dev/disk/by-id/nvme-REPLACE_ME_1"

# 1. Validate both targets positively so the 512 GB Kinoite rollback SSD cannot
#    be wiped (in the live ISO, it is also an unmounted whole NVMe disk).
test -b "$DISK0"
test -b "$DISK1"
REAL0=$(readlink -f "$DISK0")
REAL1=$(readlink -f "$DISK1")
test "$REAL0" != "$REAL1"
for d in "$REAL0" "$REAL1"; do
  test "$(lsblk -dn -o TYPE "$d")" = "disk"
  SIZE_B=$(lsblk -dn -b -o SIZE "$d")
  MODEL=$(lsblk -dn -o MODEL "$d")
  SERIAL=$(lsblk -dn -o SERIAL "$d")
  # Accept bare-metal 4 TB SN7100 drives directly, or raw-NVMe QEMU passthrough
  # drives whose host-verified serials were assigned as NOVA_DISK0/NOVA_DISK1.
  if [ "$SIZE_B" -lt 3500000000000 ]; then
    echo "Refusing undersized target (expected ~4 TB): $d ($SIZE_B bytes, $MODEL)" >&2
    exit 1
  fi
  if ! printf "%s" "$MODEL" | grep -qi "SN7100" \
    && ! printf "%s" "$SERIAL" | grep -qE "^NOVA_DISK[01]$"; then
    echo "Refusing unexpected target (expected SN7100 or NOVA_DISK0/1): $d ($MODEL, serial=$SERIAL)" >&2
    exit 1
  fi
  MOUNTS=$(lsblk -n -o MOUNTPOINTS "$d")
  if printf "%s" "$MOUNTS" | grep -q "[^[:space:]]"; then
    echo "Refusing to wipe mounted disk: $d" >&2
    exit 1
  fi
done
lsblk -d -o NAME,SIZE,MODEL,SERIAL "$REAL0" "$REAL1"
read -r -p "Type WIPE-NOVA-SN7100 to erase both disks above: " CONFIRM </dev/tty
test "$CONFIRM" = "WIPE-NOVA-SN7100"

# 2. Identical GPT layout on both SSDs: 2 GiB FAT32 ESP + bcachefs member.
for d in "$DISK0" "$DISK1"; do
  sgdisk --zap-all "$d"
  sgdisk -n 1:0:+2G -t 1:EF00 -c 1:ESP "$d"
  sgdisk -n 2:0:0   -t 2:8300 -c 2:BCACHEFS "$d"
done
partprobe "$DISK0" "$DISK1"
udevadm settle

mkfs.fat -F 32 -n NOVA_ESP0 "${DISK0}-part1"
mkfs.fat -F 32 -n NOVA_ESP1 "${DISK1}-part1"

# 3. Format encrypted 2-disk bcachefs pool with the UUID committed in
#    nixos/hosts/nova/hardware.nix, unlock in this session keyring, and mount.
bcachefs format \
  --encrypted \
  --uuid=ddad204f-110e-4266-9107-5d5534248c64 \
  --compression=zstd \
  --metadata_replicas=2 \
  --data_replicas=2 \
  --label=nvme0 "${DISK0}-part2" \
  --label=nvme1 "${DISK1}-part2"

bcachefs unlock -k session "${DISK0}-part2"
mkdir -p /mnt
mount -t bcachefs "${DISK0}-part2:${DISK1}-part2" /mnt
mkdir -p /mnt/boot /mnt/boot-fallback
mount "${DISK0}-part1" /mnt/boot
mount "${DISK1}-part1" /mnt/boot-fallback

# 4. Verify each mountpoint independently before installing.
test "$(findmnt -rn -o FSTYPE --mountpoint /mnt)" = "bcachefs"
test "$(findmnt -rn -o FSTYPE --mountpoint /mnt/boot)" = "vfat"
test "$(findmnt -rn -o FSTYPE --mountpoint /mnt/boot-fallback)" = "vfat"
test "$(readlink -f "$(findmnt -rn -o SOURCE --mountpoint /mnt/boot)")" = "$(readlink -f "${DISK0}-part1")"
test "$(readlink -f "$(findmnt -rn -o SOURCE --mountpoint /mnt/boot-fallback)")" = "$(readlink -f "${DISK1}-part1")"

# Confirm committed UUID and ESP labels match nixos/hosts/nova/hardware.nix.
blkid "${DISK0}-part1" "${DISK1}-part1" "${DISK0}-part2"
'
```

### 3.2 Install NixOS

Bring up networking on the live ISO (`nmtui` or ethernet) and clone or mount a
standalone checkout of `dotfiles` at the tested commit (not a linked Git
worktree whose `.git` file points outside the checkout). Phase 3.1 uses the root
UUID and ESP labels already committed in `nixos/hosts/nova/hardware.nix`, so
install directly and fail closed on any step:

```bash
sudo bash -euo pipefail -c '
SRC="/path/to/dotfiles"
UPSTREAM="git@github.com:happy-dude/dotfiles.git"
git -C "$SRC" rev-parse --verify HEAD >/dev/null
# Generate Secure Boot signing keys inside /mnt/var/lib/sbctl using the
# installer'\''s locked `sbctl` before `lzbt` runs during `nixos-install`.
# (Not yet exercised on a fresh empty install; `nova` migrated from GRUB.)
sbctl create-keys \
  --database-path /mnt/var/lib/sbctl \
  --export /mnt/var/lib/sbctl/keys
test -f /mnt/var/lib/sbctl/keys/db/db.key
test -f /mnt/var/lib/sbctl/keys/db/db.pem
nixos-install --root /mnt --flake "$SRC#nova" --no-root-passwd
nixos-enter --root /mnt -c "passwd schan"
mkdir -p /mnt/home/schan
git clone "$SRC" /mnt/home/schan/dotfiles
git -C /mnt/home/schan/dotfiles remote set-url origin "$UPSTREAM"
git -C /mnt/home/schan/dotfiles rev-parse --verify HEAD >/dev/null
chown -R 1000:100 /mnt/home/schan/dotfiles
'
```

`passwd schan` must run through `nixos-enter --root /mnt` (the live installer
has no `schan` account) and does not echo characters while typing. Setting
`origin` to `$UPSTREAM` avoids a broken remote after the installer checkout is
gone. Lanzaboote writes `\EFI\BOOT\BOOTX64.EFI` onto both ESPs (with
`canTouchEfiVariables = false` so host NVRAM stays untouched), and `thunderbolt`
in initrd lets you test-boot `nova` from the ACASIS enclosure (with Secure Boot
still disabled) before opening the ThinkPad.

## Phase 4: Swap drives and migrate user data read-only

1. On `worldmind`, close Emacs, browsers, and Flatpaks first, then pause
   `rclone-box-org-bisync` (`pause_org` in
   [the Box Org runbook](rclone-box-org.md)), run one reviewed normal sync
   against the existing baseline
   (`systemctl --user start rclone-box-org-bisync.service`) and verify
   `rclone check ~/org box:org --config ~/.config/rclone/rclone.conf --filter-from ~/.config/rclone/org-bisync.filter`
   is clean so any pending local deletions are already flushed before `nova`
   creates a fresh bisync baseline. Then shut down `worldmind`.
2. Swap drives once: move the 512 GB Kinoite SSD into the ACASIS enclosure and
   install both 4 TB SN7100 SSDs internally.
3. Boot `nova`, log in on a TTY (`Ctrl+Alt+F3`) as `schan` **before** the first
   graphical Plasma login, and connect to the network (`nmtui` or ethernet) so
   Home Manager can fetch its closure:
   - Create `~/box/org` and `~/org -> ~/box/org` **before** activating Home
     Manager (`emacs/default.nix` creates `~/org/Archive` and `~/org/roam`,
     which would make `~/org` a real directory and nest a later symlink as
     `~/org/org`).
   - Stop any running Fcitx 5, move any unmanaged first-login `~/.config/fcitx5`
     aside (`rimeValidate` refuses an unmanaged `profile`), and bootstrap Home
     Manager (`-b pre-hm-bak` backs up any starter `~/.config/fish/config.fish`
     instead of deleting it):

     ```fish
     function nova_first_hm_bootstrap
       test ! -e ~/org -o -L ~/org; or begin
         echo "Refusing to overwrite existing ~/org directory; move its contents into ~/box/org first." >&2
         return 1
       end
       mkdir -p ~/box/org; or return 1
       test -L ~/org; or ln -s ~/box/org ~/org; or return 1
       test (readlink -f ~/org) = (readlink -f ~/box/org); or return 1

       fcitx5-remote -e 2>/dev/null; or true
       pkill -f '/bin/fcitx[5]'; or true
       if test -d ~/.config/fcitx5
         test ! -e ~/.config/fcitx5.pre-hm-bak; or begin
           echo "~/.config/fcitx5.pre-hm-bak already exists; inspect and move aside manually." >&2
           return 1
         end
         mv ~/.config/fcitx5 ~/.config/fcitx5.pre-hm-bak; or return 1
       end

       nix run --no-update-lock-file ~/dotfiles#home-manager -- \
         switch --flake ~/dotfiles --show-trace --no-update-lock-file -b pre-hm-bak
     end
     nova_first_hm_bootstrap
     functions -e nova_first_hm_bootstrap
     ```

     Plain `--flake ~/dotfiles`, `scripts/update.sh`, and
     `apply-portable-series.sh` select `homeConfigurations.schan` automatically
     on `nova`.

   - Set per-directory bcachefs options **before** copying files into those
     directories (`bcachefs-tools` 1.39+ uses `set-file-option`; existing inode
     numbers cannot change in place and non-empty directories return
     `ENOTEMPTY`):

     ```fish
     mkdir -p ~/.local/share/Steam/steamapps ~/.wine ~/vms ~/src/kernel-builds
     bcachefs set-file-option --inodes_32bit=1 ~/.local/share/Steam/steamapps ~/.wine
     bcachefs set-file-option --data_replicas=1 ~/vms ~/src/kernel-builds
     ```

   - Optional:
     `sudo bcachefs set-file-option --data_replicas=1 /var/lib/libvirt/images`
     before creating VM disks.
4. Connect the ACASIS enclosure holding the 512 GB Kinoite SSD, unlock its LUKS
   volume read-only, and mount `/var/home/schan` read-only (e.g. `/mnt/old`).
5. Copy personal data and machine-local state with `rsync -aHA --info=progress2`
   (omitting `-X` avoids copying Fedora `security.selinux` labels onto NixOS,
   and also drops `user.*` xattrs such as Dolphin per-folder views; if you want
   to keep `user.*` while dropping SELinux labels, pass `-X` as non-root `schan`
   or filter out `security.selinux`):
   - **Personal trees:** copy `Downloads`, `Documents` (including `OSCAR_Data`),
     `Pictures`, `Videos`, `Music`, `Dygma`, `sources`, `plum`, `~/.mail/`,
     `~/.wine/`, `~/.renpy/`, and local Git repos into `~/`; copy
     `~/.local/share/fonts/canto-hk/` (skipping the `home-manager` symlink);
     copy `/mnt/old/org/` into `~/box/org/` with `--exclude='.dir-locals.el'` so
     Kinoite's Home Manager store symlink does not overwrite `nova`'s.
   - **Firefox profiles:** `~/.mozilla/firefox/` and/or
     `~/.config/mozilla/firefox/` (or the Flatpak path); close Firefox first and
     skip `~/.cache/mozilla/`. Nixpkgs wraps `firefox`, `firefox-nightly`, and
     `thunderbird` with `MOZ_LEGACY_PROFILES=1`, which ignores `[Install*]` in
     `installs.ini` and opens whichever profile carries `Default=1` in
     `profiles.ini`. Move `Default=1` in `~/.mozilla/firefox/profiles.ini` to
     the active Nightly profile (`bzpsjv0b.default-nightly`) and pass
     `firefox -P default-release` when launching stable Firefox.
   - **Flatpak data -> native XDG paths:** copy app state out of
     `/mnt/old/.var/app/<app-id>/` (skipping `cache/` and `.ld.so`):
     - `org.mozilla.thunderbird/.thunderbird/` -> `~/.thunderbird/` (move
       `Default=1` in `~/.thunderbird/profiles.ini` to the active
       `default-release` profile because of `MOZ_LEGACY_PROFILES=1`, and rewrite
       Kinoite `/var/home/schan/` paths to `/home/schan/` in `prefs.js`, Steam
       `libraryfolders.vdf`, Okular `docdata/*.xml`, Wine `.desktop` files under
       `~/.local/share/applications/wine/`, and `~/.local/share/z/data`)
     - `com.valvesoftware.Steam/.local/share/Steam/` -> `~/.local/share/Steam/`
       and `com.valvesoftware.Steam/.steam/` -> `~/.steam/`
     - `io.github.ungoogled_software.ungoogled_chromium/config/chromium/` ->
       stage outside `~/.config/chromium/` (for example
       `~/Downloads/flatpak-chromium-bak/`) rather than copying over the live
       directory: Home Manager manages `Dictionaries/` and
       `External Extensions/` under `~/.config/chromium/`, and Ungoogled
       Chromium on `nova` stays a clean compatibility fallback profile without
       migrated content-blocking extensions (import only bookmarks if needed)
     - `com.transmissionbt.Transmission/config/transmission/` ->
       `~/.config/transmission/`
     - `org.libreoffice.LibreOffice/config/libreoffice/` ->
       `~/.config/libreoffice/`
     - `org.videolan.VLC/config/vlc/` -> `~/.config/vlc/`
     - `com.interversehq.qView/config/qView/` -> `~/.config/qView/`
     - `com.sleepfiles.OSCAR/config/OSCAR_Team/` -> `~/.config/OSCAR_Team/`
       (OSCAR 2.x reads `OSCAR 2.0.conf` and keeps its SQLite database in its
       own `~/Documents/OSCAR20_Data`; let its first-launch wizard migrate from
       `~/Documents/OSCAR_Data`)
     - `org.kde.okular/data/okular/docdata/` -> `~/.local/share/okular/docdata/`
     - `org.audacityteam.Audacity/{config,data}/audacity/` ->
       `~/.config/audacity/` and `~/.local/share/audacity/`
     - `org.mozilla.vpn/{config/mozilla,data/Mozilla}` -> `~/.config/mozilla/`
       and `~/.local/share/Mozilla/`
     - `org.signal.Signal/config/Signal/` -> `~/.config/Signal/`
   - **Secrets and local state:** `~/.ssh/`, `~/.gnupg/` (remove stale
     cross-host `.#lk*.worldmind.*` / `pubring.db.lock` lockfiles if copied from
     a running GnuPG host), `~/.password-store/`, `~/.pki/`, `~/.dvdcss/`,
     `~/.config/gh/`, `~/.config/rclone/rclone.conf`,
     `~/.config/git/local.config`, `~/.config/nix/local.conf`,
     `~/.config/fish/secrets.fish`, `~/.config/emacs/custom.el`,
     `~/.config/{Bazecor,solaar,qalculate,ghidra,kdeconnect}/`,
     `~/.local/share/{kwalletd,keyrings,okular,wallpapers,z}/`,
     `~/.local/share/fish/fish_history`, `~/.bash_history`,
     `~/.local/share/Anki2/`,
     `~/.local/share/fcitx5/rime/{*.userdb,user.yaml,sync}`, and agent runtime
     state (`~/.omp/agent/`, `~/.claude/`, `~/.codex/`,
     `~/.config/opencode/local.json`, `~/.local/share/opencode/`, excluding Home
     Manager symlink trees such as `agents/`, `skills/`, and `themes/`).
   - **Optional KDE state:** `~/.config/kwinoutputconfig.json` (restores monitor
     scales, VRR policies, multi-monitor positions, and the PG278QR ICC path
     once `~/Downloads` is copied), `~/.config/okularpartrc` (keeps custom
     `[Reviews]` annotation tools; `plasma-manager` writes only declared keys),
     and `~/.config/arkrc`. Re-pick `~/Pictures/6rIHE2YR.png` as wallpaper after
     copying `~/Pictures`.
   - **Skip:** `/var/home/nix`, `~/.local/share/nix`, `~/.nix-*`,
     `~/.local/state/{nix,home-manager}`, `~/.local/share/flatpak/`,
     `~/.cache/`, Home Manager symlinks, and `*-bisync-ready` markers.
6. Unmount and keep the 512 GB Kinoite SSD untouched as a cold rollback for 2–4
   weeks.

## First boot after the physical SSD swap

Run these steps once `nova` boots natively from the internal ThinkPad M.2 slots
(with BIOS Secure Boot disabled until keys are enrolled below):

1. On a **fresh Lanzaboote install**, pull `dotfiles`, remove any stale Kinoite
   `~/.gnupg/` store links copied from `worldmind`, verify Secure Boot signing
   keys exist (required by `lanzabooteKeysPresent`), and switch NixOS and Home
   Manager (fail-closed). If migrating an existing GRUB `nova` install instead,
   follow the ESP free-space preflight in **Enable UEFI Secure Boot with
   Lanzaboote** below before running `nixos-rebuild switch`:

   ```fish
   function nova_first_boot_switch
     cd ~/dotfiles; or return 1
     git pull --ff-only; or return 1
     for f in ~/.gnupg/gpg.conf ~/.gnupg/gpg-agent.conf
       if test -L $f; and not test -e $f
         rm $f; or return 1
       end
     end
     if not sudo test -f /var/lib/sbctl/keys/db/db.key -a -f /var/lib/sbctl/keys/db/db.pem
       sudo nix run --no-update-lock-file ~/dotfiles#nixosConfigurations.nova.pkgs.sbctl -- create-keys; or return 1
     end
     sudo nixos-rebuild switch --flake ~/dotfiles#nova --show-trace --no-update-lock-file; or return 1
     home-manager switch --flake ~/dotfiles --show-trace --no-update-lock-file; or return 1
   end
   nova_first_boot_switch
   functions -e nova_first_boot_switch
   ```

2. Verify hardware bring-up on the ThinkPad P1 Gen 8:
   - Display/GPU: `vainfo` (Intel iHD VA-API), `vulkaninfo --summary`,
     `ddcutil detect` (external monitors), and confirm OLED 3200×2000 VRR + 125%
     scaling.
   - Audio/cameras/wireless: `wpctl status` (SOF speakers/mics + cameras), Wi-Fi
     7 BE201, Bluetooth 5.4, and `fprintd-enroll` (Synaptics `06cb:00f9` —
     lockscreen/`sudo`/`polkit-1` use fingerprint while `plasmalogin` uses
     password so KWallet auto-unlocks).
   - Apps: verify Firefox Nightly opens `bzpsjv0b.default-nightly`, Thunderbird
     opens `rb709rf3.default-release`, Plasma Browser Integration + Mozilla VPN
     native messaging hosts connect, Chromium/Bazecor/Signal run natively on
     Wayland (`NIXOS_OZONE_WL=1`), Zoom renders sharp under Wayland with
     `xwayland=false` and Fcitx 5 (wrapped by `desktop-apps/default.nix`; set
     `ZOOM_XWAYLAND=1` only to opt out), re-enable battery percentage in the
     Battery tray settings after any panel rebuild, and re-pick
     `~/Pictures/6rIHE2YR.png` as desktop wallpaper if panel creation reset it.
3. Proceed to Phase 5 below once `nova` is running on internal SSDs with normal
   thermals to seed `~/box` and arm `rclone-box-bisync.timer` and
   `rclone-box-org-bisync.timer`.

### Enable UEFI Secure Boot with Lanzaboote

`nixos/hosts/nova/hardware.nix` configures dual-ESP Lanzaboote (`v1.2.0`) on
`/boot` and `/boot-fallback` (`configurationLimit = 8`,
`pkiBundle = "/var/lib/sbctl"`, `canTouchEfiVariables = false`), keeping
`measuredBoot` and `autoEnrollKeys` off for dual-ESP safety (Lanzaboote issues
#649 and #651) while signing `fwupd`'s EFI capsule updater automatically. NixOS
26.11's kernel configuration leaves `CONFIG_MODULE_SIG_FORCE` unset and sets
`CONFIG_LOCK_DOWN_KERNEL_FORCE_NONE=y`, so out-of-tree `bcachefs.ko.xz` is
expected to load under enforced Secure Boot (verify on the first enforced boot
in step 5).

1. **Preflight both ESPs, create keys, and switch** (fail-closed, when migrating
   an existing GRUB `nova` install): GRUB stores kernels and initrds under
   `<ESP>/kernels/` (up to ~1.3 GB with 10 generations), and `lzbt` does not
   prune GRUB directories. Verify both ESPs are mounted and have at least 1.2
   GiB free before `nixos-rebuild switch` runs:

   ```fish
   function nova_lanzaboote_migrate
     df -h /boot /boot-fallback; or return 1
     sudo du -xh --max-depth=1 /boot /boot-fallback; or return 1
     for esp in /boot /boot-fallback
       mountpoint -q $esp; or begin
         echo "Refusing migration: $esp is not mounted." >&2
         return 1
       end
       set -l avail (df --output=avail -B1 $esp | tail -n1 | string trim)
       if test -z "$avail"; or not string match -qr '^[0-9]+$' -- $avail
         echo "Refusing migration: could not read free space on $esp." >&2
         return 1
       end
       if test $avail -lt 1288490188
         echo "Refusing migration: $esp has less than 1.2 GiB free ($avail bytes)." >&2
         echo "Prune old GRUB generations first, then re-run:" >&2
         echo "  sudo nix-env -p /nix/var/nix/profiles/system --delete-generations +2" >&2
         echo "  sudo /run/current-system/bin/switch-to-configuration boot" >&2
         return 1
       end
     end
     if not sudo test -f /var/lib/sbctl/keys/db/db.key -a -f /var/lib/sbctl/keys/db/db.pem
       sudo nix run --no-update-lock-file ~/dotfiles#nixosConfigurations.nova.pkgs.sbctl -- create-keys; or return 1
     end
     sudo nixos-rebuild switch --flake ~/dotfiles#nova --show-trace --no-update-lock-file; or return 1
   end
   nova_lanzaboote_migrate
   functions -e nova_lanzaboote_migrate
   ```

2. **Verify signatures on BOTH ESPs:** pass `ESP_PATH` explicitly for each ESP
   so neither check depends on `sbctl`'s default ESP probe:

   ```fish
   sudo env ESP_PATH=/boot sbctl verify
   sudo env ESP_PATH=/boot-fallback sbctl verify
   sudo ls -lh /boot/EFI/BOOT/BOOTX64.EFI /boot-fallback/EFI/BOOT/BOOTX64.EFI
   ```

   Ignore unsigned GRUB-era `<ESP>/kernels/*` files for now — they are removed
   in step 3. Confirm every `EFI/BOOT/BOOTX64.EFI`,
   `EFI/systemd/systemd-bootx64.efi`, and `EFI/Linux/nixos-generation-*.efi` on
   **both** `/boot` and `/boot-fallback` reports signed.

3. **Test-boot BOTH NVMe drives with Secure Boot still disabled**, then clean
   GRUB leftovers from both ESPs:
   - Reboot normally into `systemd-boot` from NVMe 0, then reboot again and use
     ThinkPad **F12** to boot explicitly from NVMe 1. After **each** boot,
     compare the reported loader partition UUID against `NOVA_ESP0` and
     `NOVA_ESP1` so a silent fallback to NVMe 0 cannot mask a broken NVMe 1 ESP:

     ```fish
     sudo blkid -s LABEL -s PARTUUID /dev/disk/by-label/NOVA_ESP0 /dev/disk/by-label/NOVA_ESP1
     sudo bootctl status | grep -E 'Product:|Partition:|Current Entry:|Secure Boot:'
     ```

   - Once both drives boot `systemd-boot` cleanly (each reporting its own
     `PARTUUID`), remove stale unsigned GRUB directories (`grub/` **and**
     `kernels/`) on both ESPs so the 8-generation 2 GiB budget holds:

     ```fish
     sudo rm -rf /boot/grub /boot/kernels /boot-fallback/grub /boot-fallback/kernels
     df -h /boot /boot-fallback
     ```

   - **Rollback before Step 5 deletes GRUB generations (if `systemd-boot` fails
     during cutover):** boot the `nova-installer` USB, unlock and mount `/` +
     `/boot` + `/boot-fallback`, and force GRUB reinstallation with
     `NIXOS_INSTALL_BOOTLOADER=1` (without it, `install-grub.pl` sees matching
     `<ESP>/grub/state` and skips rewriting `BOOTX64.EFI`). After Step 5
     enforces Secure Boot and deletes pre-Lanzaboote GRUB generations, recover
     from the `nova-installer` USB by rebuilding a Lanzaboote generation rather
     than rolling back to unsigned GRUB:

     ```bash
     sudo nixos-enter --root /mnt -c \
       'NIXOS_INSTALL_BOOTLOADER=1 /nix/var/nix/profiles/system-<last-grub-gen>-link/bin/switch-to-configuration boot'
     ```

4. **Enter UEFI Setup Mode and enroll keys:**
   - Reboot into ThinkPad BIOS (**F1 -> Security -> Secure Boot**), enable
     **Secure Boot**, and choose **Reset to Setup Mode** (do **not** choose
     _Clear All Secure Boot Keys_, which drops `dbx`). Keep **Allow Microsoft
     3rd Party UEFI CA** enabled. Save and exit (**F10**).
   - Boot back into `nova`, confirm Setup Mode is active, and enroll your keys
     while preserving Microsoft's UEFI/Option-ROM certificates so ThinkPad
     firmware and the 512 GB Fedora Kinoite rollback SSD keep booting. If
     `efivarfs` marks `KEK` and `db` immutable (`+i`), clear `-i` on only those
     two variables using `e2fsprogs` from the pinned flake (a bcachefs-only
     install omits `chattr` from `systemPackages`; leave `dbx` untouched):

     ```fish
     function nova_lanzaboote_enroll
       set -l status_out (sudo sbctl status); or return 1
       printf '%s\n' $status_out
       printf '%s\n' $status_out | grep -qE 'Setup Mode:[[:space:]]*.*Enabled'; or begin
         echo "Refusing enrollment: UEFI Setup Mode is not enabled." >&2
         return 1
       end
       set -l e2fs (nix build --no-update-lock-file --print-out-paths --no-link ~/dotfiles#nixosConfigurations.nova.pkgs.e2fsprogs.bin); or return 1
       test -n "$e2fs"; or return 1
       set -l cleared
       for var in \
         /sys/firmware/efi/efivars/KEK-8be4df61-93ca-11d2-aa0d-00e098032b8c \
         /sys/firmware/efi/efivars/db-d719b2cb-3d3a-4596-a3bc-dad00e67656f
         if test -e "$var"
           sudo "$e2fs/bin/chattr" -i "$var"; or begin
             for prev in $cleared
               sudo "$e2fs/bin/chattr" +i "$prev" 2>/dev/null; or true
             end
             return 1
           end
           set -a cleared "$var"
         end
       end
       if not sudo sbctl enroll-keys --microsoft
         for prev in $cleared
           sudo "$e2fs/bin/chattr" +i "$prev" 2>/dev/null; or true
         end
         return 1
       end
       sudo sbctl status
     end
     nova_lanzaboote_enroll
     set -l enroll_rc $status
     functions -e nova_lanzaboote_enroll
     test "$enroll_rc" -eq 0
     ```

5. **Confirm enforcement on BOTH drives:** reboot normally and once via **F12**
   from NVMe 1 (plus test the `degraded` entry on a rehearsal or after swap),
   verifying each drive's `PARTUUID` and Secure Boot enforcement:

   ```fish
   sudo blkid -s LABEL -s PARTUUID /dev/disk/by-label/NOVA_ESP0 /dev/disk/by-label/NOVA_ESP1
   sudo bootctl status | grep -E 'Product:|Partition:|Current Entry:|Secure Boot:|TPM2'
   sudo sbctl status
   ```

   Once enforced Secure Boot works on both drives:
   - Keep an encrypted offline backup of `/var/lib/sbctl` (the signing keys are
     machine-local state outside Git and the Nix store).
   - Boot into the normal (non-degraded) Lanzaboote entry, then delete
     pre-Lanzaboote GRUB generations so `nixos-rebuild switch --rollback` cannot
     run a GRUB-era `switch-to-configuration` and overwrite `BOOTX64.EFI` with
     unsigned GRUB while Secure Boot is enforced (invoke the normal system
     profile path rather than `/run/current-system` so a degraded boot can never
     become the default):

     ```fish
     sudo nix-env -p /nix/var/nix/profiles/system --list-generations
     sudo nix-env -p /nix/var/nix/profiles/system --delete-generations <grub-gen-ids>
     sudo /nix/var/nix/profiles/system/bin/switch-to-configuration boot
     ```

## Phase 5: Seed Box and arm two-way `bisync`

Run inside `tmux` after `nova` runs on its internal SSDs:

1. Pull everything matched by `box-bisync.filter` (excludes `/org/` and editor
   lockfiles) with a read-only copy, then verify SHA-1 checksums:

   ```fish
   rclone copy box: ~/box \
     --config ~/.config/rclone/rclone.conf \
     --filter-from ~/.config/rclone/box-bisync.filter \
     --tpslimit 10 --tpslimit-burst 5 \
     --transfers 8 --checkers 8 \
     --order-by size,mixed,50 --max-backlog 200000 \
     --checksum --retries 10 --low-level-retries 20 \
     --stats 1m --log-file ~/box-initial-copy.log

   rclone check box: ~/box \
     --config ~/.config/rclone/rclone.conf \
     --filter-from ~/.config/rclone/box-bisync.filter \
     --tpslimit 10
   ```

   Keep other Box clients quiet between a clean `rclone check` and the real
   `--resync` below: `rclone check` only reports drift, and
   `--resync-mode newer` cannot resolve a file deleted remotely after the check
   (it would look local-only and re-upload). If `rclone check` or `--dry-run`
   reports unexpected diffs or deletions, reconcile them before arming the
   timer.

2. Verify `test (readlink -f ~/org) = (readlink -f ~/box/org)` and confirm
   `RCLONE_TEST` exists on both sides of each root pair (create
   `~/box/RCLONE_TEST` and copy to `box:RCLONE_TEST` only on a confirmed
   first-time bootstrap; never recreate a missing sentinel on an armed pair).
3. Initialize each bisync pair separately:
   - **Org (`~/org` <-> `box:org`):** follow
     [the Box Org runbook](rclone-box-org.md).
   - **Full Box excluding `/org/` (`~/box` <-> `box:`):** `box-bisync` shares
     the unit's exact flags, filter, and workdir. Pass `--resync-mode newer` so
     remote edits made during the initial copy win:

     Run the dry-run first and inspect its output:

     ```fish
     box-bisync --resync --resync-mode newer --dry-run --verbose
     ```

     Only after verifying the dry-run output, run the real resync and arm the
     timer:

     ```fish
     box-bisync --resync --resync-mode newer --verbose
     and touch ~/.local/state/rclone/box-bisync/box-bisync-ready
     and systemctl --user start rclone-box-bisync.timer
     ```

## Dead-drive replacement

1. Boot from the surviving SSD's UEFI fallback (`\EFI\BOOT\BOOTX64.EFI`) and
   pick the **`degraded`** specialisation UKI in `systemd-boot` (`degraded=very`
   on `/`; `nofail` skips the missing ESP).
2. Power off, replace the failed SSD with a blank 4 TB SSD, and boot back into
   `degraded`.
3. Rebuild both partitions on the replacement drive:
   - Create the same two partitions (`2 GiB EF00`, `8300`) and format Partition
     1 with `mkfs.fat -F 32 -n NOVA_ESP0` (or `NOVA_ESP1`, matching the slot).
   - Mount the new ESP (`sudo mount /boot` or `/boot-fallback`), verify with
     `findmnt`, and run `sudo nixos-rebuild boot --flake ~/dotfiles#nova` (or
     `sudo /nix/var/nix/profiles/system/bin/switch-to-configuration boot`
     offline). Never run `/run/current-system/bin/switch-to-configuration` from
     a `degraded` boot — it points at the `degraded` specialisation and would
     make it the default boot entry.
   - Add Partition 2 (`sudo bcachefs device add --label=nvmeX / <new-part2>`),
     find the dead index with `bcachefs fs usage /`, remove it
     (`sudo bcachefs device remove --force <dead-idx> /`), and wait for
     replication (`sudo bcachefs reconcile wait /`).
4. `bcachefs reconcile` restores 2-replica data from the surviving SSD; files
   marked `data_replicas=1` (`~/vms`, `~/src/kernel-builds`) that lived only on
   the failed SSD must be restored or rebuilt separately.
5. Reboot into the default `systemd-boot` entry (not `degraded`) and confirm
   normal two-disk mount.

Mirroring protects against single-drive failure and bit-rot, not theft, physical
loss, or synced deletions. Keep periodic encrypted off-device backups for
irreplaceable data outside Git and Box.
