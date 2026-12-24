# Build the pre-switch ESP verification script for `nova`'s mirrored EFI
# partitions. Parameterized on tool paths and target specs so `nixos/check.nix`
# can execute the exact production script against stubbed mounts (valid pair,
# duplicate block device, wrong filesystem type, and wrong block device).
{
  lib,
  mountpointBin,
  findmntBin,
  readlinkBin,
  espSpecs,
}: let
  checkOneEsp = spec: ''
    esp=${lib.escapeShellArg spec.mount}
    expected_dev=${lib.escapeShellArg spec.device}
    if ! ${mountpointBin} -q "$esp"; then
      echo "Refusing bootloader update: $esp is not mounted (nofail ESP missing)." >&2
      exit 1
    fi
    fstype="$(${findmntBin} -no FSTYPE --mountpoint "$esp" || true)"
    if [ "$fstype" != "vfat" ]; then
      echo "Refusing bootloader update: $esp has filesystem '$fstype' (expected vfat)." >&2
      exit 1
    fi
    raw_src="$(${findmntBin} -no SOURCE --mountpoint "$esp" || true)"
    if [ -z "$raw_src" ]; then
      echo "Refusing bootloader update: could not determine mount source for $esp." >&2
      exit 1
    fi
    src="$(${readlinkBin} -f "$raw_src" || printf '%s' "$raw_src")"
    want="$(${readlinkBin} -f "$expected_dev" || true)"
    if [ -z "$want" ] || [ "$src" != "$want" ]; then
      echo "Refusing bootloader update: $esp is backed by '$src' (expected '$expected_dev' -> '$want')." >&2
      exit 1
    fi
    case "$seen_sources" in
      *"|$src|"*)
        echo "Refusing bootloader update: duplicate ESP mount source $src at $esp." >&2
        exit 1
        ;;
    esac
    seen_sources="$seen_sources|$src|"
  '';
in ''
  case "''${2-}" in
    test|dry-activate) ;;
    *)
      seen_sources=""
      ${lib.concatMapStringsSep "\n" checkOneEsp espSpecs}
      ;;
  esac
''
