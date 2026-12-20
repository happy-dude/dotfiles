{
  devShells,
  homes,
  lib,
  nixosProbe,
  pkgs,
  profiles,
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
      opencode = import ../opencode/check.nix {inherit homes lib pkgs;};
    }
    (import ./profiles.nix {inherit homes lib nixosProbe pkgs;})
    (import ./python.nix {inherit lib pkgs;})
    (import ./rainbow-palette.nix {inherit pkgs;})
    (import ./secrets.nix {inherit pkgs self;})
    (import ./shell.nix {inherit lib pkgs;})
    (import ./workflow.nix {inherit lib pkgs;})
    (import ../aerc/check.nix {inherit homes lib pkgs;})
    (import ../agents/check.nix {inherit homes lib pkgs;})
    (import ../desktop-apps/check.nix {
      homes = homes // {nixos-probe = nixosProbe;};
      inherit lib pkgs;
    })
    (import ../devshells/check.nix {inherit devShells homes lib pkgs;})
    (import ../emacs/check.nix {inherit homes lib pkgs;})
    (import ../ghostty/check.nix {
      homes = homes // {nixos-probe = nixosProbe;};
      inherit lib pkgs;
    })
    (import ../git/check.nix {inherit pkgs;})
    (import ../kwi/check.nix {inherit homes lib pkgs profiles self;})
    (import ../mail/check.nix {inherit homes lib pkgs;})
    (import ../plasma/check.nix {inherit homes lib pkgs self;})
    (import ../rclone/check.nix {inherit pkgs;})
    (import ../rime/check.nix {inherit lib pkgs;})
    (import ../virtme-ng/check.nix {inherit homes lib pkgs;})
    (import ../vim/check.nix {inherit homes lib pkgs;})
    (import ../yt-dlp/check.nix {inherit homes lib pkgs;})
    (import ../zed/check.nix {inherit homes lib pkgs profiles;})
  ]
