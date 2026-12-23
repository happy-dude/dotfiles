{
  homes,
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  vimSrc = lib.fileset.toSource {
    root = ./..;
    fileset = ./.;
  };
  languageServers = import ../lib/language-servers.nix {inherit lib pkgs;};
  rainbowColours = pkgs.writeText "rainbow-delimiters.json" (
    builtins.toJSON (import ../lib/rainbow-delimiters.nix)
  );
  sensitivePaths = pkgs.writeText "sensitive-paths.json" (
    builtins.toJSON (import ../lib/sensitive-paths.nix)
  );
  # Use profile-independent derivation names so Nix collapses identical
  # profile inputs into one build by construction while still building a
  # separate check whenever any input differs for a profile.
  mkProfileCheck = _: home: let
    parserDirectory = home.config.xdg.dataFile."nvim/site/parser".source;
    queryDirectory = home.config.xdg.dataFile."nvim/site/queries".source;
    # Home Manager registers the native package directory under an
    # absolute path, unlike the entries this module declares itself.
    pluginDirectory =
      home.config.home.file."${home.config.home.homeDirectory}/.local/share/nvim/site/pack/hm".source;
    neovim = home.config.programs.neovim.finalPackage;
    neovimConfig = pkgs.writeText "dotfiles-neovim-test.vim" ''
      ${home.config.programs.neovim.extraConfig}
    '';
  in
    mkCheck {
      name = "dotfiles-neovim-profile-check-item";
      script = ''
        mkdir -p data/nvim/site/pack home/cache home/state fixture
        ln -s ${parserDirectory} data/nvim/site/parser
        ln -s ${queryDirectory} data/nvim/site/queries
        ln -s ${pluginDirectory} data/nvim/site/pack/hm
        printf '%s\n' '* Parser check' > fixture/check.org

        HOME="$PWD/home" \
        XDG_CACHE_HOME="$PWD/home/cache" \
        XDG_DATA_HOME="$PWD/data" \
        XDG_STATE_HOME="$PWD/home/state" \
          ${neovim}/bin/nvim \
            --headless \
            -u ${neovimConfig} \
            fixture/check.org \
            -l ${./tests/org.lua}

        HOME="$PWD/home" \
        XDG_CACHE_HOME="$PWD/home/cache" \
        XDG_DATA_HOME="$PWD/data" \
        XDG_STATE_HOME="$PWD/home/state" \
          ${neovim}/bin/nvim \
            --headless \
            -u ${neovimConfig} \
            -l ${./tests/codecompanion.lua}

        # The colorscheme block only runs under a colour terminal.
        DOTFILES_RAINBOW_PALETTE=${rainbowColours} \
        DOTFILES_SENSITIVE_PATHS=${sensitivePaths} \
        TERM=xterm-256color \
        HOME="$PWD/home" \
        XDG_CACHE_HOME="$PWD/home/cache" \
        XDG_DATA_HOME="$PWD/data" \
        XDG_STATE_HOME="$PWD/home/state" \
          ${neovim}/bin/nvim \
            --headless \
            -u ${neovimConfig} \
            -l ${./tests/startup.lua}

        # matchtag.lua locates the repository from its own store path and
        # reads parsers from MATCHTAG_TREESITTER_RUNTIME.
        MATCHTAG_TREESITTER_RUNTIME="$PWD/data/nvim/site" \
        HOME="$PWD/home" \
          ${neovim}/bin/nvim \
            --headless \
            -u NONE \
            -i NONE \
            -l ${vimSrc}/vim/tests/matchtag.lua

      '';
    };
  profileChecks = lib.mapAttrsToList mkProfileCheck homes;
  # Vim has no headless Lua entry point like the Org check; load the
  # configuration in silent Ex mode and fail on any recorded error.
  mkVimStartupCheck = _: home:
    mkCheck {
      name = "dotfiles-vim-startup-check-item";
      tools = [home.config.programs.vim.package];
      script = ''
        mkdir -p home
        # Silent Ex mode never queries the terminal, so declare the colour
        # depth the colorscheme guard expects; :cquit fails the check when the
        # expected scheme is not the one in effect, tests/rainbow.vim fails
        # it when the rainbow plugin does not use the palette,
        # tests/sensitive-paths.vim when the credential paths did not reach
        # cache.vim, and tests/mappings.vim when a key this configuration
        # owns is mapped from the wrong place.
        DOTFILES_RAINBOW_PALETTE=${rainbowColours} \
        DOTFILES_SENSITIVE_PATHS=${sensitivePaths} \
        HOME="$PWD/home" TERM=xterm-256color vim -es --cmd 'set t_Co=256' \
          -c 'redir! > messages.txt' -c 'silent messages' -c 'redir END' \
          -c 'if get(g:, "colors_name", "") !=# "gruvbox-material" | cquit | endif' \
          -c 'source ${./tests/rainbow.vim}' \
          -c 'source ${./tests/sensitive-paths.vim}' \
          -c 'source ${./tests/mappings.vim}' \
          -c 'qa!' </dev/null
        test -f messages.txt
        if grep -E '^E[0-9]+' messages.txt; then
          echo "Vim reported errors while loading its configuration" >&2
          exit 1
        fi
      '';
    };
  vimStartupChecks = lib.mapAttrsToList mkVimStartupCheck homes;
in {
  # coc-settings.json drives its language servers by bare command; assert each
  # command it names resolves to a package in the shared server table. The
  # servers are supplied as tools rather than the whole profile: building the
  # full home.path (tens of GB) would make `nix flake check` run out of disk on
  # CI, which only evaluates the profiles on push.
  coc-language-servers = mkCheck {
    name = "coc-language-servers";
    tools = [pkgs.jq] ++ languageServers.packages;
    script = ''
      missing=""
      # Extensions start clangd, rust-analyzer, and zuban through their own
      # path keys rather than the languageserver table.
      jq -er '
        if (.languageserver | type == "object" and length > 0) then
          [.languageserver[].command, ."clangd.path", ."rust-analyzer.server.path", ."zuban.path"]
          | if all(.[]; type == "string" and length > 0) then unique[]
            else error("expected nonempty server commands") end
        else error("expected a languageserver table") end
      ' ${./.vim/coc-settings.json} >commands
      while IFS= read -r cmd; do
        command -v "$cmd" >/dev/null || missing="$missing $cmd"
      done <commands
      [ -z "$missing" ] || {
        echo "coc-settings.json names servers with no matching package:$missing" >&2
        exit 1
      }
      # The Perl entry runs the interpreter itself, so a bare perl on PATH
      # would satisfy command -v without the language-server module.
      perl -MPerl::LanguageServer -e1
      echo "all coc-settings.json language servers resolve"
    '';
  };
  editor-search-highlight = mkCheck {
    name = "editor-search-highlight-test";
    tools = [
      pkgs.neovim
      pkgs.vim
    ];
    script = ''
      # search.vim locates the repository from its own store path.
      export HOME="$PWD/home"
      mkdir -p "$HOME"
      vim -Nu NONE -i NONE -es -S ${vimSrc}/vim/tests/search.vim
      nvim --headless -u NONE -i NONE -S ${vimSrc}/vim/tests/search.vim
    '';
  };
  editor-perl-substitute = mkCheck {
    name = "editor-perl-substitute-test";
    tools = [
      pkgs.neovim
      pkgs.perl
      pkgs.vim
    ];
    script = ''
      export HOME="$PWD/home"
      mkdir -p "$HOME"
      vim -Nu NONE -i NONE -es -S ${vimSrc}/vim/tests/substitute.vim
      nvim --headless -u NONE -i NONE -S ${vimSrc}/vim/tests/substitute.vim
    '';
  };
  editor-secret-state = mkCheck {
    name = "editor-secret-state-test";
    tools = [
      pkgs.neovim
      pkgs.vim
    ];
    script = ''
      export HOME="$PWD/home"
      # A config directory other than ~/.config: XDG config entries must be
      # guarded in both places.
      export XDG_CONFIG_HOME="$HOME/relocated-config"
      export DOTFILES_CACHE_VIM=${./.vim/vimrc_dir/cache.vim}
      export DOTFILES_SENSITIVE_PATHS=${sensitivePaths}
      mkdir -p "$HOME"
      vim -Nu NONE -i NONE -es -S ${./tests/secret-state.vim}
      nvim --headless -u NONE -i NONE -S ${./tests/secret-state.vim}
    '';
  };
  neovim-profile = mkCheck {
    name = "dotfiles-neovim-profile-check";
    script = lib.concatStringsSep "\n" (lib.unique (map (check: "test -e ${check}") profileChecks));
  };
  vim-startup = mkCheck {
    name = "dotfiles-vim-startup-check";
    script = lib.concatStringsSep "\n" (lib.unique (map (check: "test -e ${check}") vimStartupChecks));
  };
}
