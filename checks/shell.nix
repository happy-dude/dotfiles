{
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};

  scriptsSrc = lib.fileset.toSource {
    root = ./..;
    fileset = ../scripts;
  };
  suiteSrc = lib.fileset.toSource {
    root = ./..;
    fileset = lib.fileset.unions [
      ../scripts
      ../other/firefox/chrome/userChrome.css
    ];
  };
  fishSrc = lib.fileset.toSource {
    root = ./..;
    fileset = ../fish;
  };
  zshSrc = lib.fileset.toSource {
    root = ./..;
    fileset = ../zsh/.config/zsh;
  };

  # One derivation per suite names failures and lets Nix run them at once.
  # Read ../scripts directly so attrNames does not force string-interpolating
  # the whole flake source tree; suiteSrc narrows each derivation's inputs.
  suites =
    map (entry: lib.removeSuffix ".sh" (lib.removePrefix "test_" entry))
    (lib.filter (
        entry: lib.hasPrefix "test_" entry && lib.hasSuffix ".sh" entry
      )
      (builtins.attrNames (builtins.readDir ../scripts)));

  suiteName = name: "test-" + lib.replaceStrings ["_"] ["-"] name;

  suiteCheck = name:
    mkCheck {
      name = "dotfiles-${suiteName name}";
      tools = [
        pkgs.bash
        pkgs.git
        pkgs.gnutar
        pkgs.gzip
        # lint_commits runs the repository's commit-message linter.
        pkgs.prettier
        pkgs.python3
      ];
      script = ''bash ${suiteSrc}/scripts/test_${name}.sh'';
    };
in
  {
    shellcheck = mkCheck {
      name = "dotfiles-shellcheck";
      tools = [
        pkgs.bash
        pkgs.shellcheck
      ];
      script = ''
        for script in ${scriptsSrc}/scripts/*.sh ${scriptsSrc}/scripts/lib/*.sh; do
          bash -n "$script"
          shellcheck -x -a "$script"
        done
      '';
    };

    shell-tree-listing = mkCheck {
      name = "dotfiles-shell-tree-listing";
      tools = [pkgs.fish pkgs.zsh pkgs.eza];
      script = ''
        export HOME="$TMPDIR/home"
        mkdir -p "$HOME" tree/sub
        touch tree/sub/nested-file
        for alias in lt lg; do
          fish --no-config -c "source ${fishSrc}/fish/.config/fish/config.fish; $alias tree" >listing 2>err
          test ! -s err || { cat err >&2; exit 1; }
          grep -Fq nested-file listing
          zsh -dfc "typeset -a POWERLEVEL9K_LEFT_PROMPT_ELEMENTS; source ${zshSrc}/zsh/.config/zsh/.zshrc; eval '$alias tree'" >listing 2>err
          test ! -s err || { cat err >&2; exit 1; }
          grep -Fq nested-file listing
        done
      '';
    };

    fish-syntax = mkCheck {
      name = "dotfiles-fish-syntax";
      tools = [pkgs.fish];
      # Discover every tracked Fish file recursively; a top-level glob misses
      # functions/, conf.d/, and completions/ under fish/.config/fish.
      script = ''
        checked=0
        while IFS= read -r -d "" script; do
          fish --no-execute "$script"
          checked=$((checked + 1))
        done < <(
          find ${fishSrc}/fish -type f \
            \( -name '*.fish' -o -name '*.fish.example' \) -print0
        )
        [ "$checked" -gt 0 ] || {
          echo "no Fish files were checked" >&2
          exit 1
        }
        echo "checked $checked Fish files"
      '';
    };

    zsh-syntax = mkCheck {
      name = "dotfiles-zsh-syntax";
      tools = [pkgs.zsh];
      script = ''
        checked=0
        for script in ${zshSrc}/zsh/.config/zsh/.*.zsh \
          ${zshSrc}/zsh/.config/zsh/.z*; do
          # An unmatched glob stays a literal pattern; a matched file must
          # parse. Nothing matching at all means the files moved.
          if [ -f "$script" ]; then
            zsh -n "$script"
            checked=$((checked + 1))
          fi
        done
        [ "$checked" -gt 0 ] || {
          echo "no Zsh files were checked" >&2
          exit 1
        }
        echo "checked $checked Zsh files"
      '';
    };
  }
  // lib.listToAttrs (
    map (name: lib.nameValuePair (suiteName name) (suiteCheck name)) suites
  )
