{
  devShells,
  homes,
  lib,
  nixosProbe,
  pkgs,
  self,
  treefmtChecks,
}: let
  codex = import ../agents/codex.nix {inherit homes pkgs;};

  # Checks are addressed by name on the command line, so two sets contributing
  # the same name would silently discard one of them.
  mergeDisjoint = lib.foldl' (
    merged: set: let
      clashing = lib.intersectLists (lib.attrNames merged) (lib.attrNames set);
    in
      if clashing == []
      then merged // set
      else throw "duplicate check names: ${lib.concatStringsSep ", " clashing}"
  ) {};
in
  mergeDisjoint [
    treefmtChecks
    {
      codex-profile-materializer = codex.checks.profileMaterializer;
      codex-agent-directory-migration = codex.checks.agentDirectoryMigration;
      dictionaries = import ../dictionaries/check.nix {inherit homes lib pkgs;};
      omp = import ../omp/check.nix {inherit homes lib pkgs;};
      opencode = import ../opencode/check.nix {inherit homes lib pkgs self;};
    }
    (import ./profiles.nix {inherit homes lib nixosProbe pkgs;})
    (import ./python.nix {inherit pkgs self;})
    (import ./rainbow-palette.nix {inherit pkgs;})
    (import ./secrets.nix {inherit pkgs self;})
    (import ./shell.nix {inherit lib pkgs self;})
    (import ./workflow.nix {inherit pkgs self;})
    (import ../aerc/check.nix {inherit homes lib pkgs self;})
    (import ../agents/check.nix {inherit pkgs;})
    (import ../devshells/check.nix {inherit devShells homes lib pkgs;})
    (import ../emacs/check.nix {inherit homes lib pkgs self;})
    (import ../ghostty/check.nix {
      homes = homes // {nixos-probe = nixosProbe;};
      inherit lib pkgs;
    })
    (import ../git/check.nix {inherit pkgs;})
    (import ../kwi/check.nix {inherit homes lib pkgs self;})
    (import ../mail/check.nix {inherit homes lib pkgs;})
    (import ../plasma/check.nix {inherit homes lib pkgs self;})
    (import ../rclone/check.nix {inherit pkgs;})
    (import ../rime/check.nix {inherit lib pkgs;})
    (import ../virtme-ng/check.nix {inherit homes lib pkgs;})
    (import ../vim/check.nix {inherit homes lib pkgs self;})
    (import ../yt-dlp/check.nix {inherit homes lib pkgs;})
    (import ../zed/check.nix {inherit homes lib pkgs;})
  ]
