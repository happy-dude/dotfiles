{
  homes,
  lib,
  pkgs,
  profiles,
  self,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  inherit (import ../lib/homes.nix {inherit lib;}) shared;
  # Filter from the raw capability records so attrNames stays lazy and every
  # check exercises the exact Kwi package its target profiles install.
  genericLinuxHomes = lib.filterAttrs (name: _: !profiles.${name}.isNixOS) homes;
  plasmaHomes = lib.filterAttrs (name: _: profiles.${name}.desktop == "plasma") homes;
  hasGenericLinux = lib.any (p: !p.isNixOS) (lib.attrValues profiles);
  hasPlasma = lib.any (p: p.desktop == "plasma") (lib.attrValues profiles);
  installedKwi = home: let
    installed = lib.filter (p: lib.getName p == "kwi") home.config.home.packages;
  in
    if lib.length installed == 1
    then toString (lib.head installed)
    else throw "expected one Kwi package in ${home.config.home.username}'s home.packages";
  kwiFor = set: shared set "the installed Kwi package" installedKwi;
  launchKwi = kwiFor genericLinuxHomes;
  # Pair each Plasma profile's merged kwirc with its own Kwi binary so both
  # generic-Linux and NixOS builds are launched; check-shortcuts deduplicates
  # identical (binary, kwirc) pairs at runtime.
  plasmaKwis = lib.mapAttrs (_: installedKwi) plasmaHomes;
  completionKwis = lib.unique (map installedKwi (lib.attrValues homes));
  fishCompletion = shared homes "Kwi’s Fish completion" (home: home.config.xdg.configFile."fish/completions/kwi.fish".source);
  mesa =
    shared genericLinuxHomes "the Mesa wrapper" (home:
      lib.getExe home.config.targets.genericLinux.nixGL.packages.${pkgs.stdenv.hostPlatform.system}.nixGLIntel);
  preferences = import ./check-preferences.nix {
    inherit lib pkgs self;
    homes = plasmaHomes;
  };
  graphics = (import ../lib/nixgl-environment.nix).gl;
  # Only the launcher is under comparison; don't compile an unpatched Kwi too.
  upstreamDesktop = pkgs.replaceVars "${self.inputs.kwi_src}/data/org.kde.kwi.desktop.in" {
    KWI_APP_ID = "org.kde.kwi";
    KWI_DISPLAY_NAME = "Kwi";
    KWI_EXECUTABLE = "kwi";
  };
  probeShell = pkgs.writeShellScript "kwi-check-shell" ''
    exec ${pkgs.python3.interpreter} ${./check_launch.py} --probe shell "$@"
  '';
in
  {
    kwi-fish-completions = mkCheck {
      name = "kwi-fish-completions";
      tools = [pkgs.fish];
      script = ''
        export HOME="$PWD/home" XDG_CONFIG_HOME="$PWD/config"
        mkdir -p "$HOME" "$XDG_CONFIG_HOME/fish/completions" 'sample dir'
        ln -s ${fishCompletion} "$XDG_CONFIG_HOME/fish/completions/kwi.fish"
        touch sample-file
        expect() {
          local actual
          actual=$(fish -c 'complete -C "$argv[1]"' -- "$1" | cut -f1 | sort)
          if [[ $actual != "$2" ]]; then
            printf '%s: expected <%s>, got <%s>\n' "$1" "$2" "$actual" >&2
            return 1
          fi
        }
        for kwi_pkg in ${lib.escapeShellArgs completionKwis}; do
          PATH="$kwi_pkg/bin:$PATH"
          expect 'kwi --sp' --split
          expect 'kwi --split ' "$(printf '%s\n' above below left right)"
          expect 'kwi --split=be' --split=below
          expect 'kwi --workdir sam' 'sample dir/'
          expect 'kwi --workdir=sam' '--workdir=sample dir/'
          export KWI_SESSION_ID=25b499d3-ce4c-4f22-8ef2-8c205762c567
          expect 'kwi --split right --target ' "$KWI_SESSION_ID"
          expect 'kwi --workdir "sample dir" -e fish --no-conf' --no-config
          expect 'kwi fish --workdir' ""
        done
      '';
    };
  }
  // lib.optionalAttrs hasGenericLinux {
    kwi-launch = mkCheck {
      name = "kwi-launch";
      script = ''
        ${lib.getExe' pkgs.desktop-file-utils "desktop-file-validate"} \
          ${launchKwi}/share/applications/org.kde.kwi.desktop

        umask 077
        mkdir -p home runtime config data cache state empty 'working directory'
        drivers=$(${mesa} ${lib.getExe' pkgs.coreutils "printenv"} LIBGL_DRIVERS_PATH)
        ${lib.getExe' pkgs.coreutils "env"} -i \
          HOME="$PWD/home" SHELL=${probeShell} PATH=/no-profile-bin LANG=C.UTF-8 \
          XDG_RUNTIME_DIR="$PWD/runtime" XDG_CONFIG_HOME="$PWD/config" \
          XDG_DATA_HOME="$PWD/data" XDG_CACHE_HOME="$PWD/cache" XDG_STATE_HOME="$PWD/state" \
          XDG_DATA_DIRS="$PWD/empty" XDG_CONFIG_DIRS="$PWD/empty" \
          DBUS_SYSTEM_BUS_ADDRESS="unix:path=$PWD/no-system-bus" \
          QT_QPA_PLATFORM=offscreen QT_QUICK_BACKEND=software \
          ${lib.getExe' pkgs.coreutils "timeout"} -k 3s 180s \
          ${lib.getExe' pkgs.dbus "dbus-run-session"} \
            --dbus-daemon=${lib.getExe' pkgs.dbus "dbus-daemon"} \
            --config-file=${pkgs.dbus}/share/dbus-1/session.conf -- \
            ${pkgs.python3.interpreter} ${./check_launch.py} \
              ${launchKwi} ${upstreamDesktop} "$drivers" ${lib.escapeShellArgs graphics}
      '';
    };
  }
  // lib.optionalAttrs hasPlasma {
    kwi-preferences = preferences;
    kwi-shortcuts = import ./check-shortcuts.nix {
      inherit lib pkgs preferences;
      kwis = plasmaKwis;
    };
  }
