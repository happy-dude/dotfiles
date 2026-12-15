{
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  pythonSrc = lib.fileset.toSource {
    root = ./..;
    fileset = lib.fileset.unions [
      ../pyproject.toml
      (lib.fileset.fileFilter (file: file.hasExt "py" || file.hasExt "pyi") ./..)
    ];
  };
in {
  python = mkCheck {
    name = "dotfiles-python-checks";
    tools = [
      pkgs.findutils
      pkgs.prettier
      pkgs.python3
      pkgs.ruff
    ];
    script = ''
      ruff check --no-cache ${pythonSrc}
      # compileall exits zero even when it compiles nothing.
      find ${pythonSrc} -name '*.py' -print -quit | grep -q .
      PYTHONPYCACHEPREFIX="$TMPDIR/pycache" python3 -m compileall -q ${pythonSrc}
      shopt -s nullglob
      test_files=(${pythonSrc}/scripts/test_*.py)
      ((''${#test_files[@]} > 0))
      for test_file in "''${test_files[@]}"; do
        python3 "$test_file"
      done
    '';
  };
}
