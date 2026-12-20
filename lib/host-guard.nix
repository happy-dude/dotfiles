# Build the activation shell guard that refuses a generic-Linux profile on
# NixOS and vice versa. Production binds `marker` to `/etc/NIXOS` with no
# environment bypass; checks pass a temporary fixture path directly.
{
  isNixOS,
  lib,
  marker ? "/etc/NIXOS",
}: let
  escaped = lib.escapeShellArg marker;
in
  if isNixOS
  then ''
    if [ ! -e ${escaped} ]; then
      echo "Refusing to activate NixOS profile (isNixOS = true) on a non-NixOS host." >&2
      exit 1
    fi
  ''
  else ''
    if [ -e ${escaped} ]; then
      echo "Refusing to activate generic-Linux profile (isNixOS = false) on NixOS; use a host profile such as .#schan@nova." >&2
      exit 1
    fi
  ''
