{
  lib,
  pkgs,
  kwis,
  preferences,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  # OSC 2 reports which PTY received an ordinary line, without matching pixels
  # or depending on a particular interactive shell or prompt.
  probeShell = pkgs.writeShellScript "kwi-shortcut-probe" ''
    printf '\033]2;kwi-probe-ready\007'
    while IFS= read -r line; do
      tty > "$XDG_RUNTIME_DIR/$line.tty"
      printf '\033]2;kwi-probe-%s\007' "$line"
    done
  '';
  exercise = pkgs.writeShellScript "exercise-kwi-shortcuts" ''
    set -eu
    "$KWI_BIN" &
    gui=$!
    trap 'kill "$gui" 2>/dev/null || true' EXIT
    window() {
      echo "Waiting for the Kwi PTY title: $1" >&2
      xdotool search --onlyvisible --sync --limit 1 --name "kwi-probe-$1"
    }

    chord() { xdotool key ctrl+grave "$1"; }
    focused() { test "$(window "$1")" = "$first"; }
    label() {
      xdotool type "$1"
      xdotool key Return
      focused "$1"
    }

    # Check the grid sizes the two child processes actually see. Qt lays out
    # asynchronously; equal pixel halves may differ by one terminal cell.
    expect_size() {
      local axis=0 delta attempt
      local -a a b
      [[ $1 != columns ]] || axis=1
      for ((attempt=0; attempt<400; attempt++)); do
        read -ra a < <(stty -F "$(<"$XDG_RUNTIME_DIR/$2.tty")" size) || continue
        read -ra b < <(stty -F "$(<"$XDG_RUNTIME_DIR/$4.tty")" size) || continue
        delta=$((a[axis] - b[axis]))
        case $3 in
          more) ((delta > 1)) && return 0 ;;
          less) ((delta < -1)) && return 0 ;;
          equal) ((delta >= -1 && delta <= 1)) && return 0 ;;
        esac
        sleep .025
      done
      echo "Expected $2 $3 $1 than $4, got ''${a[axis]} vs ''${b[axis]}" >&2
      return 1
    }

    first=$(window ready)
    xdotool windowfocus --sync "$first" windowsize --sync "$first" 1000 720
    label left
    chord backslash; focused ready; label top
    chord Left; focused left
    chord Right; focused top
    chord minus; focused ready; label bottom
    chord Up; focused top
    chord Down; focused bottom
    chord bracketright; focused left
    chord bracketleft; focused bottom

    # With the bottom-right pane focused, moving right shrinks its width;
    # moving up grows its height. Both dividers can be restored at once.
    chord shift+Right; expect_size columns left more bottom
    chord shift+Up; expect_size rows top less bottom
    chord equal
    expect_size columns left equal bottom
    expect_size rows top equal bottom
    chord shift+Left; expect_size columns left less bottom
    chord shift+Down; expect_size rows top more bottom

    xdotool key ctrl+d; focused top
    chord t; focused ready; label tabtwo
    chord 1; focused top
    xdotool key alt+2; focused tabtwo
    chord n
    second=$(window ready)
    test "$second" != "$first"
  '';
in
  mkCheck {
    name = "kwi-shortcuts";
    script = ''
      umask 077
      # kwi-preferences leaves each profile's merged files in its output.
      # Skip duplicate Xvfb runs only when both the Kwi binary and merged
      # kwirc digest match.
      declare -A seen=()
      run_case() {
        local name=$1 kwi_bin=$2 kwirc=$3 key
        key="$kwi_bin:$(${lib.getExe' pkgs.coreutils "sha256sum"} "$kwirc" | ${lib.getExe' pkgs.coreutils "cut"} -d' ' -f1)"
        if [[ -n ''${seen[$key]:-} ]]; then
          return 0
        fi
        seen[$key]=1
        cd "$(mktemp -d)"
        mkdir -p home runtime config data cache state empty
        install -m600 "$kwirc" config/kwirc
        env -i HOME="$PWD/home" SHELL=${probeShell} LANG=C.UTF-8 \
          KWI_BIN="$kwi_bin" \
          PATH=${lib.makeBinPath [pkgs.xdotool pkgs.coreutils]} \
          XDG_RUNTIME_DIR="$PWD/runtime" XDG_CONFIG_HOME="$PWD/config" \
          XDG_DATA_HOME="$PWD/data" XDG_CACHE_HOME="$PWD/cache" XDG_STATE_HOME="$PWD/state" \
          XDG_DATA_DIRS="$PWD/empty" XDG_CONFIG_DIRS="$PWD/empty" \
          DBUS_SYSTEM_BUS_ADDRESS="unix:path=$PWD/no-system-bus" \
          QT_QPA_PLATFORM=xcb QT_QUICK_BACKEND=software \
          ${lib.getExe' pkgs.coreutils "timeout"} -k 2s 180s ${lib.getExe pkgs.xvfb-run} --auto-display --wait=0 \
            ${lib.getExe' pkgs.dbus "dbus-run-session"} --dbus-daemon=${lib.getExe' pkgs.dbus "dbus-daemon"} \
            --config-file=${pkgs.dbus}/share/dbus-1/session.conf -- ${exercise}
      }
      ${lib.concatStringsSep "\n" (lib.mapAttrsToList (
          name: kwi: ''run_case ${lib.escapeShellArg name} ${lib.escapeShellArg "${kwi}/bin/kwi"} ${lib.escapeShellArg "${preferences}/${name}/config/kwirc"}''
        )
        kwis)}
    '';
  }
