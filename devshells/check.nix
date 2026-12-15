{
  devShells,
  homes,
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  inherit (import ../lib/homes.nix {inherit lib;}) shared;
  expectedShells = [
    "chess"
    "gameboy"
    "kernel"
    "music"
    "reversing"
    "sicp"
    "windows"
    "xv6"
  ];
  actualShells = builtins.sort builtins.lessThan (lib.attrNames devShells);
  findVirtme = list: lib.findFirst (p: lib.getName p == "virtme-ng") null list;
  homeVirtme = shared homes "the installed virtme-ng derivation" (
    home: let
      pkg = findVirtme home.config.home.packages;
    in
      if pkg != null
      then builtins.unsafeDiscardStringContext pkg.drvPath
      else throw "virtme-ng missing from ${home.config.home.username}'s home.packages"
  );
  kernelInputs = devShells.kernel.nativeBuildInputs;
  kernelInputNames = map lib.getName kernelInputs;
  indexOf = target: list:
    lib.lists.findFirstIndex (x: x == target) null list;
  sparseIndex = indexOf "sparse" kernelInputNames;
  smatchIndex = indexOf "smatch" kernelInputNames;
  hasKmod = lib.elem "kmod" kernelInputNames;
  shellVirtme = findVirtme kernelInputs;
  shellVirtmeDrv =
    if shellVirtme != null
    then builtins.unsafeDiscardStringContext shellVirtme.drvPath
    else null;
  # Representative devShell-only packages that must not creep into daily profiles.
  shellOnlyPackages = [
    "binwalk"
    "mit-scheme"
    "racket"
    "stockfish"
  ];
  leakedPackages = lib.concatLists (lib.mapAttrsToList (
      name: home: let
        installed = map lib.getName home.config.home.packages;
        leaked = lib.filter (p: lib.elem p installed) shellOnlyPackages;
      in
        map (p: "${name}: devShell-only package ${p} leaked into home.packages") leaked
    )
    homes);
  sicpHook = pkgs.writeText "sicp-shell-hook.sh" (devShells.sicp.shellHook or "");
  windowsHook = pkgs.writeText "windows-shell-hook.sh" (devShells.windows.shellHook or "");
in {
  devshells-contracts = mkCheck {
    name = "devshells-contracts";
    script = ''
      ${lib.optionalString (actualShells != expectedShells) ''
        echo "unexpected devShells set: got [${lib.concatStringsSep ", " actualShells}], expected [${lib.concatStringsSep ", " expectedShells}]" >&2
        exit 1
      ''}
      ${lib.optionalString (shellVirtmeDrv == null) ''
        echo "virtme-ng missing from devShells.kernel" >&2
        exit 1
      ''}
      ${lib.optionalString (shellVirtmeDrv != null && shellVirtmeDrv != homeVirtme) ''
        echo "devShells.kernel (${shellVirtmeDrv}) and Home Manager profiles (${homeVirtme}) do not share the same virtme-ng derivation" >&2
        exit 1
      ''}
      ${lib.optionalString (!hasKmod) ''
        echo "kmod (depmod) missing from devShells.kernel" >&2
        exit 1
      ''}
      ${lib.optionalString (sparseIndex == null || smatchIndex == null || sparseIndex > smatchIndex) ''
        echo "devShells.kernel must list sparse before smatch so standalone sparse wins PATH" >&2
        exit 1
      ''}
      ${lib.optionalString (leakedPackages != []) ''
        ${lib.concatMapStringsSep "\n" (p: "echo ${lib.escapeShellArg p} >&2") leakedPackages}
        exit 1
      ''}

      # Execute hooks in a subshell and assert the exported values in a child process.
      got_default=$(env -i HOME="$TMPDIR/home" ${pkgs.bash}/bin/bash -c 'source ${sicpHook}; ${pkgs.bash}/bin/bash -c "printf %s \"\$PLTUSERHOME\""')
      [[ $got_default == "$TMPDIR/home/.local/share/racket-sicp" ]] || {
        echo "sicp PLTUSERHOME default mismatch: $got_default" >&2
        exit 1
      }
      got_xdg=$(env -i HOME="$TMPDIR/home" XDG_DATA_HOME="$TMPDIR/xdg-data" ${pkgs.bash}/bin/bash -c 'source ${sicpHook}; ${pkgs.bash}/bin/bash -c "printf %s \"\$PLTUSERHOME\""')
      [[ $got_xdg == "$TMPDIR/xdg-data/racket-sicp" ]] || {
        echo "sicp PLTUSERHOME XDG mismatch: $got_xdg" >&2
        exit 1
      }
      got_rel_sicp=$(env -i HOME="$TMPDIR/home" XDG_DATA_HOME="relative/data" ${pkgs.bash}/bin/bash -c 'source ${sicpHook}; ${pkgs.bash}/bin/bash -c "printf %s \"\$PLTUSERHOME\""')
      [[ $got_rel_sicp == "$TMPDIR/home/.local/share/racket-sicp" ]] || {
        echo "sicp PLTUSERHOME must ignore relative XDG_DATA_HOME: $got_rel_sicp" >&2
        exit 1
      }
      got_wine_default=$(env -i HOME="$TMPDIR/home" ${pkgs.bash}/bin/bash -c 'source ${windowsHook}; ${pkgs.bash}/bin/bash -c "printf %s \"\$WINEPREFIX\""')
      [[ $got_wine_default == "$TMPDIR/home/.local/share/wine-windows-devshell" ]] || {
        echo "windows WINEPREFIX default mismatch: $got_wine_default" >&2
        exit 1
      }
      got_wine=$(env -i HOME="$TMPDIR/home" XDG_DATA_HOME="$TMPDIR/xdg-data" ${pkgs.bash}/bin/bash -c 'source ${windowsHook}; ${pkgs.bash}/bin/bash -c "printf %s \"\$WINEPREFIX\""')
      [[ $got_wine == "$TMPDIR/xdg-data/wine-windows-devshell" ]] || {
        echo "windows WINEPREFIX mismatch: $got_wine" >&2
        exit 1
      }
      got_rel_wine=$(env -i HOME="$TMPDIR/home" XDG_DATA_HOME="relative/data" ${pkgs.bash}/bin/bash -c 'source ${windowsHook}; ${pkgs.bash}/bin/bash -c "printf %s \"\$WINEPREFIX\""')
      [[ $got_rel_wine == "$TMPDIR/home/.local/share/wine-windows-devshell" ]] || {
        echo "windows WINEPREFIX must ignore relative XDG_DATA_HOME: $got_rel_wine" >&2
        exit 1
      }
      echo "verified devShell set, sparse/smatch order, kmod, shared virtme-ng, no home leakage, and hook isolation"
    '';
  };
}
