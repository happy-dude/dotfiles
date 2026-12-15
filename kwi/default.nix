{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (config.dotfiles.profile) isNixOS;
  graphics = import ../lib/nixgl-environment.nix;
  kwi = pkgs.kwi.overrideAttrs (old: {
    # makeSession launches standalone tabs and splits; the KPart starts its own
    # children with the embedding application's environment. The patch covers
    # only the nixGL names (omitted on NixOS, where nixGL is not used): the Qt
    # wrapper's QT_PLUGIN_PATH, NIXPKGS_QT6_QML_IMPORT_PATH and XDG_DATA_DIRS
    # entries still reach the PTYs, and programs Kwi opens through KIO keep its
    # whole environment. Drop this patch when Kwi can unset inherited variables
    # for standalone PTYs without overriding presets.
    # refs: https://invent.kde.org/utilities/kwi/-/blob/a8a75669784bb03be46500d4dce68cbee770e531/src/TabModel.cpp#L27-42
    # https://invent.kde.org/utilities/kwi/-/blob/a8a75669784bb03be46500d4dce68cbee770e531/src/kpart/Part.cpp#L516-559
    patches =
      (old.patches or [])
      ++ lib.optionals (!isNixOS) [
        (pkgs.replaceVars ./terminal-environment.patch {
          nixGLVariables = lib.concatMapStringsSep ", " (var: "QStringLiteral(${builtins.toJSON var})") graphics.gl;
        })
      ];
    # Exec and TryExec need an absolute path for launchers without a Nix PATH.
    # The pattern also matches inside `TryExec=`. nixGL rewrites the path to
    # the wrapped output on generic Linux. Leave StartupWMClass alone.
    # Drop the substitution when upstream emits absolute desktop commands.
    # ref: https://invent.kde.org/utilities/kwi/-/blob/a8a75669784bb03be46500d4dce68cbee770e531/data/org.kde.kwi.desktop.in#L82-83
    postPatch =
      (old.postPatch or "")
      + ''
        substituteInPlace data/org.kde.kwi.desktop.in \
          --replace-fail 'Exec=@KWI_EXECUTABLE@' 'Exec=@KDE_INSTALL_FULL_BINDIR@/@KWI_EXECUTABLE@'
      '';
  });
in {
  home.packages = [(config.lib.nixGL.wrap kwi)];
  xdg.configFile."fish/completions/kwi.fish".source = ../fish/.config/fish/completions/kwi.fish;
}
