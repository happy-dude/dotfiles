{
  description = "schan Home Manager configuration";

  inputs = {
    # Specify the source of Home Manager and Nixpkgs.
    nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.zst";

    # Stable NixOS channel for host OS configurations (separate from unstable HM).
    nixpkgs-nixos.url = "https://channels.nixos.org/nixos-26.11/nixexprs.tar.zst";

    # UEFI Secure Boot (signed systemd-boot + UKIs) for NixOS hosts.
    lanzaboote = {
      url = "github:nix-community/lanzaboote/v1.2.0";
      inputs.nixpkgs.follows = "nixpkgs-nixos";
      inputs.rust-overlay.follows = "rust-overlay";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # treefmt.nix owns the formatter selection and exclusions behind `nix fmt`.
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # neovim nightly overlay
    # https://github.com/nix-community/neovim-nightly-overlay
    neovim-nightly-overlay = {
      url = "github:nix-community/neovim-nightly-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Firefox Nightly prebuilt binaries for native NixOS profiles.
    # https://github.com/nix-community/flake-firefox-nightly
    firefox-nightly = {
      url = "github:nix-community/flake-firefox-nightly";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # ghostty
    # https://ghostty.org/docs/install/binary#nix-flake
    # https://github.com/ghostty-org/ghostty/blob/main/flake.nix
    ghostty = {
      url = "github:ghostty-org/ghostty";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Use KDE's official GitHub mirror; invent.kde.org returns HTTP 403 to
    # GitHub Actions runners on git+https clones.
    kwi_src = {
      url = "github:KDE/kwi/master";
      flake = false;
    };

    # Prezto includes Git submodules, which the flake lock records explicitly.
    prezto = {
      url = "git+https://github.com/sorin-ionescu/prezto?submodules=1";
      flake = false;
    };

    # nixGL
    # https://nix-community.github.io/home-manager/index.xhtml#sec-usage-gpu-non-nixos
    # https://github.com/nix-community/nixGL
    nixgl = {
      url = "github:nix-community/nixGL";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # User-scoped declarative Flatpak management where hasFlatpak holds.
    nix-flatpak = {
      url = "github:gmodena/nix-flatpak?ref=v0.7.0";
    };

    # Declarative KDE Plasma preferences for Plasma profiles.
    plasma-manager = {
      url = "github:nix-community/plasma-manager";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };

    # Rust toolchains with rustc-dev, used to build RustOwl.
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Source-only Rime schema inputs. Nix flake updates advance their locked
    # revisions; Home Manager links their data into the writable Rime tree.
    rime_bopomofo = {
      url = "github:rime/rime-bopomofo";
      flake = false;
    };
    rime_cangjie = {
      url = "github:rime/rime-cangjie";
      flake = false;
    };
    rime_cantonese = {
      url = "github:rime/rime-cantonese";
      flake = false;
    };
    rime_essay = {
      url = "github:rime/rime-essay";
      flake = false;
    };
    rime_jyutping = {
      url = "github:rime/rime-jyutping";
      flake = false;
    };
    rime_loengfan = {
      url = "github:CanCLID/rime-loengfan";
      flake = false;
    };
    rime_luna_pinyin = {
      url = "github:rime/rime-luna-pinyin";
      flake = false;
    };
    rime_prelude = {
      url = "github:rime/rime-prelude";
      flake = false;
    };
    rime_stroke = {
      url = "github:rime/rime-stroke";
      flake = false;
    };
    rime_terra_pinyin = {
      url = "github:rime/rime-terra-pinyin";
      flake = false;
    };

    # Fish plugin sources not packaged suitably in Nixpkgs.
    fish_tide = {
      url = "github:IlanCosman/tide";
      flake = false;
    };
    fish_z = {
      url = "github:jethrokuan/z";
      flake = false;
    };

    # Rolling source inputs consumed by local Nix modules.
    roswell_src = {
      url = "github:roswell/roswell";
      flake = false;
    };

    virtme_ng_src = {
      url = "github:arighi/virtme-ng";
      flake = false;
    };

    # Pinned: vim/default.nix fixes the pnpm dependency hash for this tree.
    coc_zuban = {
      url = "github:yaegassy/coc-zuban?rev=bdd08b4e20868d1f0155f934946e4cea0c33c252";
      flake = false;
    };

    rustowl_src = {
      url = "github:cordx56/rustowl?ref=v0.4.0";
      flake = false;
    };

    # Rolling upstream agent skill repositories. `nix flake update` advances
    # their locked revisions; agents/default.nix links named skill directories
    # explicitly rather than auto-enabling arbitrary future upstream skills.
    janestreet_agent_skills = {
      url = "github:janestreet/agent_skills";
      flake = false;
    };

    mattpocock_skills = {
      url = "github:mattpocock/skills";
      flake = false;
    };
  };

  outputs = {
    nixpkgs,
    nixpkgs-nixos,
    home-manager,
    ghostty,
    treefmt-nix,
    self,
    ...
  } @ inputs: let
    lib = nixpkgs.lib;
    system = "x86_64-linux";
    pkgs = import nixpkgs {
      inherit system;
      config.allowUnfreePredicate = pkg:
        builtins.elem (lib.getName pkg) [
          "zoom"
        ];
      overlays = [
        inputs.neovim-nightly-overlay.overlays.default
        inputs.rust-overlay.overlays.default
        ghostty.overlays.default
        (import ./kwi/overlay.nix {
          src = inputs.kwi_src;
          inherit ghostty;
        })
      ];
    };
    # Explicit per-machine capability facts. Modules read these through
    # config.dotfiles.profile instead of comparing the username; flake-level
    # composition (module imports below) reads them here directly. Adding a
    # machine means stating its facts here.
    profiles = {
      "schan@nova" = {
        username = "schan";
        desktop = "plasma";
        nixPackage = null;
        hasRustup = true;
        hasFlatpak = false;
        hasSolaar = true;
        hostFcitx = true;
        managePlasmaPanels = true;
        isNixOS = true;
      };
      schan = {
        username = "schan";
        desktop = "plasma";
        nixPackage = null;
        hasRustup = true;
        hasFlatpak = true;
        hasSolaar = true;
        hostFcitx = true;
        managePlasmaPanels = false;
        isNixOS = false;
      };
      stachan = {
        username = "stachan";
        desktop = "gnome";
        nixPackage = pkgs.nixVersions.latest;
        hasRustup = false;
        hasFlatpak = false;
        hasSolaar = false;
        hostFcitx = false;
        managePlasmaPanels = false;
        isNixOS = false;
      };
    };
    # Import nixGL once against this flake's pkgs so genericLinux profiles share
    # one evaluation without instantiating nixpkgs a second time.
    nixglPackages.${system} = import inputs.nixgl {inherit pkgs;};
    # Build a Home Manager config from a machine's capability record.
    mkHome = profile:
      home-manager.lib.homeManagerConfiguration {
        inherit pkgs;
        extraSpecialArgs = {inherit inputs nixglPackages profile;};

        modules =
          [
            ./home.nix
            ./lib/profile.nix
            ./aerc
            ./agents
            ./bat
            ./desktop-apps
            ./dictionaries
            ./emacs
            ./fish
            ./fonts
            ./fzf
            ./ghostty
            ./git
            ./gnome
            ./gpg
            ./kwi
            ./mail
            ./nix
            ./omp
            ./opencode
            ./rclone
            ./rime
            ./rime/fcitx.nix
            ./roswell
            ./rustowl
            ./tldr
            ./tmux
            ./vim
            ./virtme-ng
            ./xdg
            ./yt-dlp
            ./zed
            ./zsh
          ]
          # Modules built on an external module's options (nix-flatpak,
          # plasma-manager) are composed here, because those options do not
          # exist without the import. Modules that use only core options
          # (gnome, rime/fcitx.nix) guard themselves on dotfiles.profile.
          ++ lib.optionals profile.hasFlatpak [
            inputs.nix-flatpak.homeManagerModules.nix-flatpak
            ./flatpak
          ]
          ++ lib.optionals (profile.desktop == "plasma") [
            inputs.plasma-manager.homeModules.plasma-manager
            ./plasma
          ]
          ++ lib.optional (profile.desktop == "plasma") ./kwi/preferences.nix;
      };
    homes = lib.mapAttrs (_: mkHome) profiles;
    nixosConfigurations = {
      nova = nixpkgs-nixos.lib.nixosSystem {
        inherit system;
        modules = [
          inputs.lanzaboote.nixosModules.lanzaboote
          ./nixos/hosts/nova
        ];
      };
      nova-installer = nixpkgs-nixos.lib.nixosSystem {
        inherit system;
        modules = [
          ./nixos/hosts/nova/installer.nix
        ];
      };
    };
    devShells = import ./devshells {inherit inputs pkgs;};
    treefmtConfig = import ./treefmt.nix {
      inherit pkgs self treefmt-nix;
    };
    checksConfig = import ./checks {
      inherit devShells homes lib nixosConfigurations pkgs profiles self;
      treefmtChecks = treefmtConfig.checks;
    };
  in {
    homeConfigurations = homes;
    inherit nixosConfigurations;
    devShells.${system} = devShells;
    # Build against this flake's pkgs instead of home-manager.packages.${system}
    # so nixpkgs is not instantiated a second time. Mirrors home-manager's
    # flake.nix `packages.*.home-manager` call; recheck when updating home-manager.
    packages.${system}.home-manager = pkgs.callPackage "${home-manager}/home-manager" {
      path = "${home-manager}";
    };
    formatter.${system} = treefmtConfig.formatter;

    checks.${system} = checksConfig;
  };
}
