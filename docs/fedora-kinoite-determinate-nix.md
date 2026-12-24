# Fedora Kinoite with native Determinate Nix

> **Archived:** `worldmind` migrated to NixOS (`nova`) in Dec 2026 and the
> Kinoite Home Manager profile was retired after commit `54d7329a`. Kept as
> historical reference for the offline 512 GB cold-rollback SSD. On that SSD,
> check out `54d7329a` before running `home-manager switch` (`HEAD`'s `schan`
> profile sets `isNixOS = true` and `lib/host-guard.nix` refuses activation on
> non-NixOS hosts).

This runbook records the native Nix installation on `worldmind` and the checks
needed to reproduce or maintain it. The host is Fedora Kinoite with
OSTree/composefs, not NixOS. Home Manager manages the user environment; Fedora
continues to own the operating system, Flatpak, desktop portals, and host
services.

> **Validated:** 2026-07-10 on Fedora Kinoite 44.20260710.0, x86_64. The
> commands and pinned installer below are an installation record, not a promise
> that future Fedora, OSTree, systemd, util-linux, or Determinate releases
> retain the same interfaces. Re-run the major-upgrade review before carrying
> this setup into another Fedora release.

## Command labels

- **🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE** means paste the
  block into an interactive Fish terminal on `worldmind`.
- **🟨 SAVE AS A BASH SCRIPT, THEN RUN ON THE KINOITE HOST** means save the
  complete fenced block as the named file and execute it with `bash`. Do not
  paste the surrounding prose into the shell.
- **🟨 SAVE AS A SYSTEMD UNIT, THEN INSTALL ON THE KINOITE HOST** means save the
  complete fenced block as the named unit file. Do not paste it into a shell;
  the Fish block after it installs and enables the unit.

Commands that stage an OSTree deployment, write `/etc`, enable system units,
install Nix, switch Home Manager, reboot, or remove rollback state are
explicitly marked as state-changing.

## Validated architecture

| Layer                     | Owner and state                                                            |
| ------------------------- | -------------------------------------------------------------------------- |
| Operating system          | Fedora Kinoite 44, deployed through rpm-ostree with a composefs root       |
| Root filesystem           | Read-only for ordinary processes                                           |
| Dynamic `/nix` mountpoint | Created transiently during boot by `nix-ostree-mountpoint.service`         |
| Persistent Nix data       | `/var/home/nix`, mounted at `/nix` by Determinate's `nix.mount`            |
| Nix implementation        | Determinate Nix installer 3.21.5, Nix 2.34.8                               |
| SELinux                   | Enforcing, with the installer-provided Nix policy loaded                   |
| User configuration        | Generic-Linux Home Manager output `.#schan`, not NixOS                     |
| Nix package selection     | `nixPackage = null`; Home Manager must not install a competing Nix client  |
| Recovery layers           | Pinned OSTree deployments, profile/cutover backups; no native-store backup |

The validated snapshot also recorded:

- libostree 2026.2, util-linux 2.41.5, and systemd 259.7;
- `/etc/ostree/prepare-root.conf` SHA-256
  `b26eae204bcff095db0c3486428a56256ae940dda4334e8cbf700d52ee080ee2`;
- the read-only capture SHA-256
  `ba40e63bf4a153a3f69f314c6a5d2a250f5652873763a139c62838f6f60fc97e`.

The composefs root cannot create `/nix` through the installer planner's legacy
`chattr` path. OSTree's `root.transient-ro` feature allows a privileged helper
to create the mountpoint in a private mount namespace while the global root
stays read-only. Determinate then mounts persistent `/var/home/nix` at that
mountpoint and starts its daemon.

The helper is local compatibility glue. As of the validated installer release,
[Determinate issue #1445](https://github.com/DeterminateSystems/nix-installer/issues/1445)
remains open and the OSTree planner still needs this assistance on Fedora's
composefs Atomic desktops. Re-evaluate the helper whenever the installer,
OSTree, util-linux, systemd, or Fedora major version changes.

## Safety invariants

Do not continue an installation or upgrade unless all of these remain true:

1. A known-good OSTree deployment is pinned before changing early-boot state.
2. `/` is read-only outside the helper's private mount namespace.
3. Persistent Nix data lives only at `/var/home/nix`; `/nix` is its mountpoint.
4. UIDs/GIDs 30000 through 30032 do not collide with existing identities.
5. SELinux remains enforcing; do not solve Nix failures by disabling it.
6. The Determinate install plan selects the OSTree planner, Determinate Nix, and
   `/var/home/nix` persistence.
7. A locked Home Manager build succeeds before any live switch.
8. Recovery artifacts remain intact until their individual retention gates are
   satisfied and an equivalent tested recovery path exists.
9. Destructive retirement and installer uninstall are separate, explicitly
   approved operations—not troubleshooting shortcuts.

## Sources and support boundary

Primary references:

- [bootc dynamic mountpoints with `transient-ro`](https://bootc.dev/bootc/filesystem.html#dynamic-mountpoints-with-transient-ro)
- [OSTree `prepare-root` manual](https://ostreedev.github.io/ostree/man/ostree-prepare-root.html)
- [Determinate workstation installation](https://docs.determinate.systems/getting-started/individuals/)
- [Determinate OSTree planner merge](https://github.com/DeterminateSystems/nix-installer/pull/586)
- [Determinate composefs incompatibility](https://github.com/DeterminateSystems/nix-installer/issues/1445)
- [Fedora 44 Nix package change](https://fedoraproject.org/wiki/Changes/Nix_package_tool)
- [Fedora Nix RPM sources](https://src.fedoraproject.org/rpms/nix)
- [rpm-ostree administrator handbook](https://coreos.github.io/rpm-ostree/administrator-handbook/)
- [Toolbx documentation](https://containertoolbx.org/doc/)

The Fedora 44 Nix RPM is useful on conventional Fedora, but Fedora's own change
page still calls `/nix` incompatible with rpm-ostree and recommends Toolbox or a
rootless mode there. This installation therefore uses Determinate's OSTree
planner plus the local mountpoint helper. Community posts and gists are useful
leads, but they are not the authority for a future Fedora release.

The NixOS `services.flatpak` module is also not applicable: this is standalone
Home Manager on Kinoite. The separately pinned `nix-flatpak` Home Manager module
converges the declared user installation, while Fedora continues to provide the
Flatpak executable and portals. Its Home Manager service cannot manage or remove
system-scoped refs.

## 1. Preflight a fresh or migrating host

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

This block is read-only except for `sudo` credential validation:

```fish
sudo -v

printf '\n== Host and deployment ==\n'
hostnamectl
cat /etc/os-release
uname -a
rpm-ostree status
sudo ostree admin status

printf '\n== Filesystems ==\n'
findmnt -T /
findmnt -T /var/home
readlink -f /home
readlink -f "$HOME"

if test -e /nix
    ls -ldZ /nix
    findmnt -T /nix
else
    echo '/nix is absent'
end

printf '\n== Existing Nix state ==\n'
for path in \
        /var/home/nix \
        /etc/nix \
        /etc/nix-installer \
        /etc/determinate \
        /usr/local/bin/determinate-nixd \
        /etc/systemd/system/nix-directory.service \
        /etc/systemd/system/nix.mount \
        /etc/systemd/system/nix-daemon.service \
        /etc/systemd/system/nix-daemon.socket \
        /etc/systemd/system/determinate-nixd.socket
    if sudo test -e "$path"; or sudo test -L "$path"
        sudo ls -ldZ "$path"
    else
        echo "absent: $path"
    end
end

printf '\n== UID/GID collisions ==\n'
for id in (seq 30000 30032)
    getent passwd "$id"
    getent group "$id"
end

printf '\n== SELinux and space ==\n'
getenforce
sestatus
df -hT /var/home

printf '\n== Required commands ==\n'
for command_name in unshare mount install semodule restorecon
    printf '%-12s ' "$command_name"
    command -v "$command_name"; or echo MISSING
end
```

Expected properties, rather than exact output:

- The booted deployment is healthy and can be pinned.
- `/` is the read-only composefs/overlay deployment root.
- `/var/home` is persistent and has enough capacity for a Nix store.
- A fresh host has no `/nix`, `/var/home/nix`, Determinate units, or Nix build
  identities.
- SELinux is enforcing and all required commands are present.

If migrating from `nix-toolbox`, also inventory the container, its mounts, the
old store, profile links, and dirty repository/Rime state before proceeding. Do
not delete or reuse the old store.

## 2. Enable OSTree `transient-ro`

This step changes `/etc`, pins the current deployment, stages a new OSTree
deployment with the override in its initramfs, and requires a reboot.

The tested Fedora vendor file contained the composefs and read-only sysroot
settings. Preserve those vendor settings; add only the `[root]` override. Abort
and review manually if `/etc/ostree/prepare-root.conf` already exists or the
vendor file already has a `[root]` section.

The final validated override was:

```ini
[composefs]
enabled = yes
[sysroot]
readonly = true

[root]
transient-ro = true
```

`rpm-ostree initramfs-etc` reported this file as tracked. Its validated SELinux
label was `system_u:object_r:etc_t:s0`.

### 🟨 SAVE AS A BASH SCRIPT, THEN RUN ON THE KINOITE HOST

Save as `~/Downloads/enable-kinoite-transient-ro.sh`:

```bash
#!/usr/bin/env bash
set -Eeuo pipefail
IFS=$'\n\t'

vendor=/usr/lib/ostree/prepare-root.conf
override=/etc/ostree/prepare-root.conf
temporary=$(mktemp)

cleanup() {
    rm -f "$temporary"
}
trap cleanup EXIT

fail() {
    printf 'ERROR: %s\n' "$*" >&2
    exit 1
}

sudo -v
[[ -r $vendor ]] || fail "missing vendor configuration: $vendor"
sudo test ! -e "$override" || fail "override already exists: $override"
grep -Eq '^\[composefs\]$' "$vendor" || fail 'vendor composefs section is missing'
grep -Eq '^\[sysroot\]$' "$vendor" || fail 'vendor sysroot section is missing'
! grep -Eq '^\[root\]$' "$vendor" || fail 'vendor root section requires manual review'

sudo ostree admin pin booted
cp -- "$vendor" "$temporary"
printf '\n[root]\ntransient-ro = true\n' >>"$temporary"
sudo install -D -o root -g root -m 0644 "$temporary" "$override"
sudo rpm-ostree initramfs-etc --track=/etc/ostree/prepare-root.conf

sudo sed -n '1,200p' "$override"
rpm-ostree initramfs-etc
rpm-ostree status
```

Run the saved script:

```bash
bash "$HOME/Downloads/enable-kinoite-transient-ro.sh"
```

Review the staged deployment, then reboot explicitly:

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

```fish
systemctl reboot
```

After reboot, confirm that the new deployment is booted, the override is active,
root is still read-only, and `/nix` remains absent before installing the helper:

```fish
rpm-ostree status
sudo ostree admin status
findmnt -T / -o TARGET,SOURCE,FSTYPE,OPTIONS
sudo sed -n '1,200p' /etc/ostree/prepare-root.conf
rpm-ostree initramfs-etc

test ! -e /nix
and echo 'OK: /nix is absent before the helper runs'
```

## 3. Create `/nix` before Determinate's mount unit

The helper uses the documented `transient-ro` pattern: it unshares a mount
namespace, remounts the deployment root writable only inside that namespace, and
creates `/nix`. Determinate's later `nix.mount` supplies the persistent mount.

`LIBMOUNT_FORCE_MOUNT2=always` is a compatibility shim for the tested util-linux
release, not part of OSTree's general `transient-ro` contract. Re-test whether
it is still needed after a util-linux or kernel change.

### 🟨 SAVE AS A SYSTEMD UNIT, THEN INSTALL ON THE KINOITE HOST

Save this exact file as `~/Downloads/nix-ostree-mountpoint.service`:

```systemd
[Unit]
Description=Create the transient /nix mount point on OSTree
Documentation=https://bootc.dev/bootc/filesystem.html#dynamic-mountpoints-with-transient-ro
DefaultDependencies=no
ConditionPathExists=!/nix
Requires=local-fs-pre.target
After=local-fs-pre.target
Before=nix-directory.service nix.mount

[Service]
Type=oneshot
RemainAfterExit=yes
Environment=LIBMOUNT_FORCE_MOUNT2=always
ExecStart=/usr/bin/unshare --mount --propagation private -- /bin/sh -eu -c '/usr/bin/mount -o remount,rw / && /usr/bin/install -d -o root -g root -m 0755 /nix'

[Install]
RequiredBy=nix-directory.service nix.mount
```

Install, verify, and enable it. This changes `/etc/systemd/system` and starts
the helper:

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

```fish
set helper_source "$HOME/Downloads/nix-ostree-mountpoint.service"
set helper_target /etc/systemd/system/nix-ostree-mountpoint.service

sudo install -D -o root -g root -m 0644 "$helper_source" "$helper_target"
sudo systemd-analyze verify "$helper_target"
sudo systemctl daemon-reload
sudo systemctl enable --now nix-ostree-mountpoint.service

systemctl is-enabled nix-ostree-mountpoint.service
systemctl is-active nix-ostree-mountpoint.service
sudo systemctl status nix-ostree-mountpoint.service --no-pager

sudo find /etc/systemd/system \
    -maxdepth 3 \
    -type l \
    -name '*nix-ostree-mountpoint.service' \
    -printf '%p -> %l\n'
```

The enable operation creates requirements from both future installer unit names
to the helper. On the validated host those links were:

- `/etc/systemd/system/nix-directory.service.requires/nix-ostree-mountpoint.service`
- `/etc/systemd/system/nix.mount.requires/nix-ostree-mountpoint.service`

Before running the Determinate installer, these checks must pass:

```fish
systemctl is-active nix-ostree-mountpoint.service
ls -ldZ /nix
not mountpoint -q /nix
and echo 'OK: /nix exists but is not mounted yet'

set root_options (findmnt -nro OPTIONS -T /)
string match -rq '(^|,)ro(,|$)' -- "$root_options"
and echo 'OK: the global root remains read-only'
```

Warnings that `nix-directory.service` and `nix.mount` do not yet exist are
expected when the helper is enabled before the installer creates them. The
required dependency symlinks must nevertheless exist afterward.

## 4. Install pinned Determinate Nix

The validated migration retained Determinate's default telemetry behavior and
used the following exact installer artifact:

- Installer: `nix-installer 3.21.5`
- Architecture: `x86_64-linux`
- SHA-256: `ee9c560d6f093baf7a8b342d8a00e9f8b47dd4a6367f3f523482ee96897c4179`
- Persistence: `/var/home/nix`
- Distribution: Determinate Nix, not upstream Nix

For a future installation, check the current Determinate release notes and
artifact checksum first. Do not silently reuse this checksum for another
version.

### 🟨 SAVE AS A BASH SCRIPT, THEN RUN ON THE KINOITE HOST

Save as `~/Downloads/install-determinate-nix-ostree.sh`:

```bash
#!/usr/bin/env bash
set -Eeuo pipefail
IFS=$'\n\t'

version=3.21.5
expected_sha256=ee9c560d6f093baf7a8b342d8a00e9f8b47dd4a6367f3f523482ee96897c4179
url="https://github.com/DeterminateSystems/nix-installer/releases/download/v${version}/nix-installer-x86_64-linux"
installer="$HOME/Downloads/nix-installer-v${version}-x86_64-linux"
temporary="${installer}.download"

cleanup() {
    rm -f "$temporary"
}
trap cleanup EXIT

fail() {
    printf 'ERROR: %s\n' "$*" >&2
    exit 1
}

sudo -v
[[ $(uname -m) == x86_64 ]] || fail "expected x86_64, found $(uname -m)"
sudo systemctl is-active --quiet nix-ostree-mountpoint.service ||
    fail 'the OSTree mountpoint helper is not active'
[[ -d /nix ]] || fail '/nix does not exist'
mountpoint -q /nix && fail '/nix is already mounted'
sudo test ! -e /var/home/nix || fail '/var/home/nix already exists'

root_options=$(findmnt -nro OPTIONS -T /)
case ",${root_options}," in
    *,ro,*) ;;
    *) fail "the global root is not read-only: ${root_options}" ;;
esac

for dependency in \
    /etc/systemd/system/nix-directory.service.requires/nix-ostree-mountpoint.service \
    /etc/systemd/system/nix.mount.requires/nix-ostree-mountpoint.service
do
    [[ -L $dependency ]] || fail "missing dependency link: ${dependency}"
done

curl \
    --proto '=https' \
    --tlsv1.2 \
    --fail \
    --show-error \
    --location \
    --output "$temporary" \
    "$url"
printf '%s  %s\n' "$expected_sha256" "$temporary" |
    sha256sum --check --strict -
install -m 0755 "$temporary" "$installer"
[[ $("$installer" --version) == "nix-installer ${version}" ]] ||
    fail 'unexpected installer version'

printf '%s\n' \
    'Review the interactive plan before accepting it.' \
    'Abort unless it selects the OSTree planner, Determinate Nix,' \
    'and persistence at /var/home/nix.'

sudo --set-home env \
    -u ORIG_HOME \
    -u DETSYS_IDS_TELEMETRY \
    -u NIX_INSTALLER_DIAGNOSTIC_ENDPOINT \
    -u NIX_INSTALLER_PREFER_UPSTREAM_NIX \
    -u NIX_INSTALLER_NO_CONFIRM \
    -u NIX_INSTALLER_MODIFY_PROFILE \
    -u NIX_SENTRY_ENDPOINT \
    "$installer" install ostree \
    --determinate \
    --persistence /var/home/nix \
    --explain

mountpoint -q /nix || fail '/nix is not mounted after installation'
findmnt --mountpoint /nix -o TARGET,SOURCE,FSTYPE,OPTIONS
sudo ls -ldZ /var/home/nix /nix /nix/store /nix/var/nix/db
getenforce
sudo semodule -l | grep -E '^nix([[:space:]]|$)' ||
    fail 'the Nix SELinux policy is not installed'
/nix/var/nix/profiles/default/bin/nix --version
sudo test -x /nix/nix-installer || fail '/nix/nix-installer is missing'
sudo test -f /nix/receipt.json || fail '/nix/receipt.json is missing'
```

Run the saved script:

```bash
bash "$HOME/Downloads/install-determinate-nix-ostree.sh"
```

The installer creates `/var/home/nix`, `nix.mount`, daemon and socket units, Nix
build identities, the SELinux policy, `/nix/receipt.json`, and
`/usr/local/bin/determinate-nixd`. It does not need to replace an existing
Toolbox `~/.nix-profile` during the system installation.

Reboot once more and validate boot ordering before bootstrapping Home Manager.

## 5. Validate the native service after reboot

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

```fish
rpm-ostree status
findmnt -T / -o TARGET,SOURCE,FSTYPE,OPTIONS
findmnt --mountpoint /nix -o TARGET,SOURCE,FSTYPE,OPTIONS

for unit in \
        nix-ostree-mountpoint.service \
        nix-directory.service \
        nix.mount \
        ensure-symlinked-units-resolve.service \
        nix-daemon.socket \
        determinate-nixd.socket \
        nix-daemon.service
    printf '\n--- %s ---\n' "$unit"
    systemctl show "$unit" \
        -p LoadState \
        -p UnitFileState \
        -p ActiveState \
        -p SubState \
        -p Result \
        -p ConditionResult
end

/nix/var/nix/profiles/default/bin/nix --version
/nix/var/nix/profiles/default/bin/nix store info --store daemon
getenforce
sudo semodule -lfull | grep -E '(^|[[:space:]])nix([[:space:]]|$)'
sudo journalctl -b \
    -u nix-ostree-mountpoint.service \
    -u nix-directory.service \
    -u nix.mount \
    -u nix-daemon.socket \
    -u determinate-nixd.socket \
    -u nix-daemon.service \
    --no-pager
```

Expected properties:

- `/` remains read-only.
- `/nix` is mounted from the persistent `/home/nix` Btrfs path represented by
  `/var/home/nix` on the host.
- The helper, mount, daemon socket, Determinate socket, and daemon are healthy.
- `nix-directory.service` may be skipped with `ConditionPathExists=!/nix`
  because the helper already created the mountpoint. That is expected.
- The daemon store responds. A non-trusted user warning about a restricted
  client `store` setting is not a failed store check.
- Determinate authentication or update-check warnings are non-blocking when the
  machine is not logged in to FlakeHub; daemon health is evaluated separately.
- No Nix-related SELinux denial appears during a real build.

Once every property holds, pin this validated native deployment. This changes
state: the pin is the rollback target when `/nix` goes missing. Then remove the
§2 pin from the pre-install deployment, which has no `nix.mount`, so the
bootloader offers one pinned target. `ostree admin status` must show the
pre-install deployment as the rollback entry before it is unpinned.

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

```fish
sudo ostree admin pin booted
sudo ostree admin status
```

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

```fish
sudo ostree admin pin --unpin rollback
sudo ostree admin status
```

## 6. Bootstrap this Home Manager configuration

The `schan` output deliberately sets `nixPackage = null`. `nix/default.nix`
installs only the user flake configuration and locked registry, while the flake
exports its locked Home Manager package as `.#home-manager` for first use.

A fresh installation can clone normally. A Toolbox migration must first back up
and quarantine the old user profile namespace; see the
[worldmind migration history](fedora-kinoite-migration-history.md).

### 🟦 RUN DIRECTLY ON THE KINOITE HOST — FISH-COMPATIBLE

```fish
cd "$HOME/dotfiles"
set native_nix /nix/var/nix/profiles/default/bin/nix

"$native_nix" \
    --extra-experimental-features 'nix-command flakes' \
    flake check \
    --show-trace \
    --no-update-lock-file

and "$native_nix" \
    --extra-experimental-features 'nix-command flakes' \
    run --no-update-lock-file .#home-manager -- \
    build \
    --flake .#schan \
    --show-trace \
    --no-out-link \
    --no-update-lock-file
```

Review the build. The first switch changes the live user profile:

```fish
"$native_nix" \
    --extra-experimental-features 'nix-command flakes' \
    run --no-update-lock-file .#home-manager -- \
    switch \
    --flake .#schan \
    --show-trace \
    --no-update-lock-file
```

After activation, a fresh Bash and Fish login must resolve the Determinate
client from `/nix/var/nix/profiles/default/bin/nix`; the Home Manager profile
must not contain `~/.nix-profile/bin/nix`.

## 7. Application postflight

### Native Nix and Home Manager

```fish
type -a nix
readlink -f (type -p nix)
test ! -e "$HOME/.nix-profile/bin/nix"
and echo 'OK: Home Manager does not contain a competing Nix client'

nix store info --store daemon
home-manager generations | head -n 5
cd "$HOME/dotfiles"
./scripts/update.sh check
```

`update.sh check` is the final locked repository validation. It does not update
`flake.lock` or activate a new profile.

### Git filesystem monitoring and inotify

Home Manager explicitly disables Git's built-in fsmonitor while retaining the
untracked cache. If submodules are configured again, recursive traversal can
start a detached `git fsmonitor--daemon` for each initialized repository and
consume the per-user inotify capacity shared with desktop applications.
Disabling fsmonitor keeps that failure mode contained without increasing a host
sysctl.

After migrating from a profile that enabled fsmonitor, stop its daemons once:

```fish
cd "$HOME/dotfiles"

git -c core.fsmonitor=true fsmonitor--daemon stop; or true
git submodule foreach --quiet --recursive \
    'git -c core.fsmonitor=true fsmonitor--daemon stop >/dev/null 2>&1 || :'

kde-inotify-survey | jq '.totals'
```

The survey is user-scoped and does not need `sudo`. The tool is
`kdePackages.kde-inotify-survey` in nixpkgs; without installing it, substitute
`nix run nixpkgs#kdePackages.kde-inotify-survey`, which the pinned registry
resolves to this flake's locked nixpkgs. Do not accept KDE's persistent sysctl
increase merely to accommodate per-submodule Git daemons. If instance use
remains near the warning threshold after the daemons stop and a fresh login,
inspect the survey's per-process instance and watch counts before changing
`fs.inotify.max_user_instances` or `fs.inotify.max_user_watches`.

### Ghostty and tmux

The Toolbox launcher and copied icons are obsolete after native activation. The
native profile must contain Ghostty, and the removed `ghostty-toolbox` desktop
entry must be absent. tmux uses Ghostty's `extkeys` capability and CSI-u so
applications can request modified-key reporting.

```fish
ghostty --version

test ! -e "$HOME/.local/share/applications/ghostty-toolbox.desktop"
and test ! -L "$HOME/.local/share/applications/ghostty-toolbox.desktop"
and echo 'OK: copied Toolbox launcher is absent'

test ! -e "$HOME/.nix-profile/share/applications/ghostty-toolbox.desktop"
and echo 'OK: active profile contains no Toolbox launcher'

set tmux_socket "native-key-check-$fish_pid"
env TERM=xterm-ghostty \
    tmux -L "$tmux_socket" \
    -f "$HOME/.config/tmux/tmux.conf" \
    new-session -d -s validation

tmux -L "$tmux_socket" show-options -s extended-keys
tmux -L "$tmux_socket" show-options -s extended-keys-format
tmux -L "$tmux_socket" show-options -s terminal-features |
    rg 'xterm-ghostty:RGB:extkeys'
tmux -L "$tmux_socket" kill-server
```

For the end-to-end key test, open a new native Ghostty window, start a fresh
tmux client, run Codex, type one line, press Shift+Enter, and type a second
line. The unsent prompt must retain both lines. Existing clients may predate the
feature negotiation and are not a valid test.

The profile-provided desktop entry, D-Bus service, and systemd user unit start
nixGL-wrapped Ghostty without forcing software rendering. `ghostty/default.nix`
adapts these upstream files after nixGL wrapping rather than replacing them with
custom definitions. It converts bare `ghostty` launch commands to the wrapper's
absolute path, preserving upstream arguments and other metadata so activation
does not depend on a profile `PATH`. Older absolute-path templates still use
nixGL's existing rewriting. ref:
<https://github.com/ghostty-org/ghostty/commit/aa57f1f41503139fd1cc388fb923de19977e7e91>.

Before launching Fish, Ghostty's configured command removes graphics override
variables so terminal children use their own host, Nix, or Flatpak graphics
integration. The Mesa wrapper is the correct primary-GPU path for worldmind's
integrated Intel graphics; Ghostty does not need PRIME offload or a Vulkan
wrapper.

### Rime

Rime's ownership checks and `.home-manager-static` materialization separate
immutable managed schemas from writable generated schemas, learned databases,
and sync state. Preserve that boundary unless a replacement keeps the same
ownership and persistence guarantees.

Before any later ownership or persistence simplification:

1. Confirm that the active Rime directory is real and that immutable theme
   directories are Home Manager links.
2. Record all `*.userdb`, `sync/`, and `user.yaml` locations.
3. Type with several active schemas.
4. Add a harmless learned candidate, restart Fcitx, and confirm it persists.
5. Reboot and repeat before moving any state.

### bgutil yt-dlp provider

No host bridge or listening service is required. Home Manager points yt-dlp at
the locked Nixpkgs plugin, native Node runtime, and one-shot provider script in
the native store. The focused check validates plugin discovery paths, server
version, wrapper startup, and generated configuration for both profiles. The
validated provider version was 1.3.1. Avoid enabling the optional HTTP service:
the packaged upstream can listen on non-loopback addresses.

### Flatpak and other host integration

Native `/nix` does not bypass Flatpak sandboxing. Fedora remains responsible for
Flatpak and Plasma portals. The pinned `nix-flatpak` v0.7.0 Home Manager module
declares user applications in `flatpak/default.nix`. It leaves unmanaged apps,
unused runtimes, existing overrides, and updates untouched. A Home Manager
activation installs missing declarations but never changes the system Flatpak
installation.

Keep `services.flatpak.overrides` empty while using nix-flatpak v0.7.0: its
merge serializer can introduce leading empty permissions into externally managed
list entries, which Flatpak 1.18 cannot parse safely. Keep global Fcitx,
filesystem, and session-bus overrides host-managed, and isolate wrapped
application graphics state at the launcher boundary instead.

qView is declared from Flathub. Firefox Nightly is no longer a Flatpak: its
upstream community flatpakref (the `projects261` GitLab project and its
`firefoxnightly-origin` Pages remote) was archived and taken behind
authentication, so the ref stopped resolving. It is now installed from Mozilla's
official RPM repository (`https://packages.mozilla.org/rpm/firefox`, package
`firefox-nightly`) layered on the host with `rpm-ostree` — host state rather
than a Home Manager or Flatpak resource. Stable Firefox on Flathub uses the
different `org.mozilla.firefox` ID and is not a substitute for Nightly.

Zed's stable package (`pkgs.zed-editor`, `zeditor`) is managed natively by Home
Manager on both profiles rather than through `services.flatpak.packages`. This
replaces the Preview channel. `zed/default.nix` wraps `zed-editor` with Home
Manager's `nixGL` wrapper plus a Zed-only `nixVulkanIntel` launcher while
keeping global `nixGL` Vulkan disabled, and materializes the repository's
declared keys into the native writable `~/.config/zed/settings.json`
(`${config.xdg.configHome}/zed/settings.json`). `zed/settings.nix` routes the
integrated terminal shell (preserving its `fish` basename) and declared ACP
servers through `zed/host-command.nix` so Zed's GL and Vulkan wrapper variables
are stripped from those child environments. This does not sanitize LSPs, hooks,
extension binaries, or runtime-added ACP servers.

Omitting `dev.zed.Zed-Preview` from `flatpak/default.nix` causes `nix-flatpak`
to uninstall the previously managed user Flatpak at activation without
`--delete-data`, leaving `~/.var/app/dev.zed.Zed-Preview` intact; system Flatpak
refs and any unmanaged native or tarball installs are unaffected and are not
removed or migrated automatically. Runtime-only settings and application state
under `~/.var/app/dev.zed.Zed-Preview/{config/zed,data/zed}` are not copied
automatically to `~/.config/zed` and `~/.local/share/zed`. Before migrating any
state manually, close all running Zed instances, inspect and back up both the
Flatpak directories (`~/.var/app/dev.zed.Zed-Preview/config/zed` and
`~/.var/app/dev.zed.Zed-Preview/data/zed`) and any existing native directories
(`~/.config/zed` and `~/.local/share/zed`), and copy or merge needed items
selectively without overwriting existing native files. Merge settings before the
authorized Home Manager activation so it reasserts native command keys,
including replacing any copied `/app/bin/host-spawn` command. Stable and Preview
may use different channel-specific state; copying the data directory does not
guarantee that every history entry is reused.

Check menu entries, Plasma pins, and MIME defaults after the switch. References
to `dev.zed.Zed-Preview.desktop` still select Preview, and an unmanaged
`~/.local/share/applications/dev.zed.Zed.desktop` can shadow the Nix-owned
stable entry. Likewise, a manually installed `zed` command can still launch an
old tarball; the Nix command is `zeditor`. Inspect those launchers before
explicitly retiring an unmanaged installation; Home Manager does not remove it.

If a duplicate system qView ref exists, migrate it as follows:

1. Close the application and back up its existing `~/.var/app` directory.
2. Record the system and user refs, remotes, overrides, permissions, and
   commits.
3. Activate Home Manager while retaining the system ref.
4. Test the new user copy explicitly with
   `flatpak run --user com.interversehq.qView`.
5. Confirm qView preferences. The user and system scopes share the same
   application-ID-keyed paths below `~/.var/app`; no data copy is expected when
   the ID is unchanged.
6. Only after validation, explicitly uninstall the system ref without
   `--delete-data`.

While both scopes exist, unqualified `flatpak run` selects the user ref first.
Always pass `--user` or `--system` during migration, and never use
`--delete-data`: it would remove the application-ID-keyed user state and
permission-store entries shared by the migration.

Keep `dev.edfloreshz.CosmicTweaks` outside Home Manager ownership. Verify its
data and overrides before any explicit uninstall; Toolbx retirement does not
authorize its removal.

Keep the nixGL package input and per-application wrappers on generic Linux even
though Nix is native; they bridge Nix-built GUI applications to the host
graphics stack without altering the package set through a nixGL overlay. On
worldmind, Home Manager owns the wrapped Solaar executable and user autostart
entry. The host layers two RPMs: `solaar-udev`, because generic-Linux Home
Manager cannot activate udev rules from the Nix store, and `firefox-nightly`, an
application with no Flatpak source.

## Related documents

This runbook covers the reusable installation and application configuration. Two
companion documents hold the material that would otherwise churn it:

- [Upgrade and rollback](fedora-kinoite-upgrade-rollback.md) — rollback and
  recovery layers, retired Toolbx state, and the major Fedora upgrade checklist.
- [Worldmind migration history](fedora-kinoite-migration-history.md) — the dated
  `worldmind` native deployment record referenced above.
