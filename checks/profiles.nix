# Assert every profile's capability record is internally consistent.
#
# Mapping over `homes` covers both the live NixOS profile (`schan`) and the
# generic-Linux profile (`stachan`).
{
  homes,
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  canonicalZedSettings = (pkgs.formats.json {}).generate "zed-user-settings" (
    builtins.fromJSON (builtins.readFile ../zed/.config/zed/settings.json)
  );
  canonicalZedPath = builtins.unsafeDiscardStringContext (toString canonicalZedSettings);
  plainMesaDemosDrv = builtins.unsafeDiscardStringContext pkgs.mesa-demos.drvPath;

  # Each invariant returns a (possibly empty) list of human-readable problems
  # for one profile; a violation names the profile and the rule it broke.
  problemsFor = name: home: let
    p = home.config.dotfiles.profile;
    nixglPkgs = home.config.targets.genericLinux.nixGL.packages;
    installedMesaDemos = lib.findFirst (pkg: lib.getName pkg == lib.getName pkgs.mesa-demos) null home.config.home.packages;
    mesaDemosIsUnwrapped =
      installedMesaDemos
      != null
      && builtins.unsafeDiscardStringContext installedMesaDemos.drvPath == plainMesaDemosDrv;
    hasNixGLMesa = lib.any (pkg: (pkg.name or "") == "nixGLMesa") home.config.home.packages;
    zedActivationData = builtins.unsafeDiscardStringContext home.config.home.activation.zedSettingsActivation.data;
    usesCanonicalZedSettings = lib.hasInfix canonicalZedPath zedActivationData;
  in
    # Force activationPackage evaluation so config errors fail in flake check.
    builtins.seq home.activationPackage.drvPath (
      lib.optional (p.managePlasmaPanels && p.desktop != "plasma")
      "${name}: managePlasmaPanels is set on a ${p.desktop} profile — only Plasma profiles import plasma-manager"
      ++ lib.optional (p.desktop == "plasma" && p.hostFcitx && !p.isNixOS)
      "${name}: hostFcitx on Plasma assumes NixOS's /run/current-system Fcitx 5 launcher — set isNixOS = true or restore a non-NixOS launcher branch"
      ++ lib.optional (p.desktop == "plasma" && !(builtins.hasAttr p.username (import ../plasma/machines.nix)))
      "${name}: Plasma profile has no plasma/machines.nix entry — plasma/default.nix cannot evaluate without its touchpads, mice, and xwaylandScale"
      ++ lib.optional ((home.config.home.sessionVariables.NIX_PATH or null) != (home.config.systemd.user.sessionVariables.NIX_PATH or null))
      "${name}: home.sessionVariables.NIX_PATH and systemd.user.sessionVariables.NIX_PATH disagree"
      ++ lib.optional (p.isNixOS == home.config.targets.genericLinux.enable)
      "${name}: targets.genericLinux.enable must be the opposite of dotfiles.profile.isNixOS"
      ++ lib.optional ((nixglPkgs == null) != p.isNixOS)
      "${name}: targets.genericLinux.nixGL.packages must be null iff dotfiles.profile.isNixOS holds"
      ++ lib.optional (mesaDemosIsUnwrapped != p.isNixOS)
      "${name}: mesa-demos must be unwrapped iff dotfiles.profile.isNixOS holds"
      ++ lib.optional (hasNixGLMesa == p.isNixOS)
      "${name}: nixGLMesa script must be installed iff !dotfiles.profile.isNixOS"
      ++ lib.optional (usesCanonicalZedSettings != p.isNixOS)
      "${name}: zedSettingsActivation must deploy canonical unwrapped settings iff dotfiles.profile.isNixOS holds"
    );
  hostGuard = import ../lib/host-guard.nix;
  problems = lib.concatLists (lib.mapAttrsToList problemsFor homes);
in {
  # TOML parsing cannot tell whether this tealdeer build supports a selected
  # TLS backend. Even an offline invocation processes that setting.
  tealdeer-config = mkCheck {
    name = "tealdeer-config";
    script = lib.concatStringsSep "\n" (lib.mapAttrsToList (name: home: let
        inherit (home.config) programs xdg;
        deployed = home.config.home.file."${xdg.configHome}/tealdeer/config.toml".source;
      in ''
        export HOME="$TMPDIR/${name}" XDG_CONFIG_HOME="$TMPDIR/${name}/config"
        mkdir -p "$XDG_CONFIG_HOME/tealdeer"
        ln -s ${deployed} "$XDG_CONFIG_HOME/tealdeer/config.toml"
        ${lib.getExe programs.tealdeer.package} --show-paths >paths
        grep -F "$XDG_CONFIG_HOME/tealdeer/config.toml" paths
      '')
      homes);
  };

  profile-invariants = mkCheck {
    name = "profile-invariants";
    script =
      if problems == []
      then ''
        # Verify every profile deploys the hardcoded /etc/NIXOS guard (no env
        # bypass) and exercise both polarities of lib/host-guard.nix.
        ${lib.concatStringsSep "\n" (lib.mapAttrsToList (
            name: home: let
              deployed = home.config.home.activation.checkProfileHostMatch.data;
              expected = hostGuard {
                inherit lib;
                inherit (home.config.dotfiles.profile) isNixOS;
              };
            in
              assert lib.assertMsg (deployed == expected) "${name}: checkProfileHostMatch must match lib/host-guard.nix with literal /etc/NIXOS"; ""
          )
          homes)}
        (
          ${hostGuard {
          inherit lib;
          isNixOS = true;
          marker = "/dev/null";
        }}
        )
        if (
          ${hostGuard {
          inherit lib;
          isNixOS = true;
          marker = "/nonexistent-dotfiles-marker";
        }}
        ) 2>/dev/null; then
          echo "host-guard.nix allowed isNixOS=true without marker" >&2
          exit 1
        fi
        (
          ${hostGuard {
          inherit lib;
          isNixOS = false;
          marker = "/nonexistent-dotfiles-marker";
        }}
        )
        if (
          ${hostGuard {
          inherit lib;
          isNixOS = false;
          marker = "/dev/null";
        }}
        ) 2>/dev/null; then
          echo "host-guard.nix allowed isNixOS=false with marker present" >&2
          exit 1
        fi


        echo 'profile invariants hold for: ${lib.concatStringsSep ", " (lib.attrNames homes)}'

      ''
      else ''
        ${lib.concatMapStringsSep "\n" (p: "echo ${lib.escapeShellArg p} >&2") problems}
        exit 1
      '';
  };
}
