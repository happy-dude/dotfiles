# Facts about the machine a profile targets.
#
# Modules ask what a machine provides rather than which user owns it.
# flake.nix declares each machine's capability record; this module exposes
# it through options so other modules do not read the raw record.
{
  config,
  lib,
  profile,
  ...
}: let
  inherit (lib) mkOption types;
in {
  options.dotfiles.profile = {
    username = mkOption {
      type = types.str;
      description = "Login name of the user this profile belongs to.";
    };

    desktop = mkOption {
      type = types.enum ["gnome" "plasma"];
      description = "Desktop session this profile integrates with.";
    };

    nixPackage = mkOption {
      type = types.nullOr types.package;
      description = ''
        The Nix client Home Manager configures and validates settings
        against, or null when the host installs and upgrades Nix itself.
      '';
    };

    hostProvidedNix = mkOption {
      type = types.bool;
      description = ''
        The host installs and upgrades Nix itself, so Home Manager must not
        install another Nix client. User-level Nix settings remain managed.
      '';
    };

    hasRustup = mkOption {
      type = types.bool;
      description = ''
        A rustup toolchain is present outside Nix and wants shell
        completions.
      '';
    };

    hasFlatpak = mkOption {
      type = types.bool;
      description = ''
        A user Flatpak installation exists that Home Manager may manage.
      '';
    };

    hasSolaar = mkOption {
      type = types.bool;
      description = "A Logitech receiver is attached and Solaar autostarts.";
    };

    hostFcitx = mkOption {
      type = types.bool;
      description = ''
        The host installs Fcitx 5 and its Rime addon, so Home Manager must
        not install or start another daemon.
      '';
    };

    managePlasmaPanels = mkOption {
      type = types.bool;
      description = ''
        Home Manager owns the Plasma panel layout and discards panel edits
        made in the session.
      '';
    };

    isNixOS = mkOption {
      type = types.bool;
      description = ''
        The host runs NixOS, so generic-Linux XDG integration and nixGL
        wrappers are omitted.
      '';
    };
  };

  config = {
    dotfiles.profile = {
      inherit (profile) username desktop nixPackage hasRustup hasFlatpak hasSolaar hostFcitx managePlasmaPanels isNixOS;
      hostProvidedNix = profile.nixPackage == null;
    };

    home = {
      inherit (profile) username;
      homeDirectory = "/home/${profile.username}";
      # Refuse activating a generic-Linux profile on NixOS or a NixOS profile
      # on generic Linux before any file or link changes.
      activation.checkProfileHostMatch = lib.hm.dag.entryBefore ["checkLinkTargets"] (
        import ./host-guard.nix {
          inherit lib;
          inherit (config.dotfiles.profile) isNixOS;
        }
      );
    };
  };
}
