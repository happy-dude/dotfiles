# Self-contained on-demand study, debugging, and hobby shells
# (`nix develop ~/dotfiles#<name>`). Keeping seasonal and cross-compilation
# toolchains here avoids adding them to the daily Home Manager closure.
# Editors such as Neovim only see shell PATH and hooks when started from inside
# `nix develop`.
{
  inputs,
  pkgs,
}: let
  virtme-ng = import ../virtme-ng/package.nix {inherit inputs pkgs;};
  # Match LLVM to rust-bindgen's libclang major so Kbuild bindgen and
  # `make LLVM=1` agree without recompiling rust-bindgen. Symlink only the
  # clang binaries (no cc-wrapper setup-hook or `cc`/`c++`) so stdenv GCC
  # stays `$CC`, `$CXX`, and `cc`.
  bindgenLlvmMajor = pkgs.lib.versions.major pkgs.rust-bindgen-unwrapped.passthru.clang.version;

  kernelLlvm = pkgs."llvmPackages_${bindgenLlvmMajor}";
  kernelClangBin = pkgs.runCommand "kernel-clang-bin" {} ''
    mkdir -p "$out/bin"
    for tool in clang clang++ clang-cpp clang-${bindgenLlvmMajor}; do
      if [ -e "${kernelLlvm.clang}/bin/$tool" ]; then
        ln -s "${kernelLlvm.clang}/bin/$tool" "$out/bin/$tool"
      fi
    done
  '';
in {
  # Linux kernel building, cross-compilation, tracing, and upstream patch flow.
  kernel = pkgs.mkShell {
    name = "kernel";
    # Match nixpkgs' kernel builder (pkgs/os-specific/linux/kernel/build.nix)
    # so cc-wrapper's default NIX_HARDENING_ENABLE does not inject -fPIC or
    # -Werror=format-security into Kbuild invocations.
    hardeningDisable = [
      "bindnow"
      "format"
      "fortify"
      "pic"
      "stackprotector"
    ];
    RUST_LIB_SRC = "${pkgs.rustPlatform.rustLibSrc}";
    packages = with pkgs; [
      b4
      bc
      bison
      bpf-linker
      bpftools
      bpftrace
      cargo
      ccache
      clippy
      coccinelle
      dtc
      elfutils
      flex
      gdb
      gnumake
      kernelClangBin
      kernelLlvm.lld
      kernelLlvm.llvm
      kexec-tools
      kmod
      linux-manual
      ncurses
      openssl
      pahole
      perl
      picocom
      pkgconf
      pkgsCross.aarch64-multiplatform.buildPackages.gcc
      pkgsCross.armv7l-hf-multiplatform.buildPackages.gcc
      qemu
      rust-bindgen
      rustc
      rustfmt
      # mkShell builds PATH in list order (unlike home.packages' buildEnv), so
      # standalone sparse must precede smatch to own bin/{cgcc,semind,sparse}.
      sparse
      smatch
      tio
      trace-cmd
      ubootTools
      virtme-ng
    ];
  };

  # SICP runtimes for Neovim Conjure 4.60.0 (.scm -> mit-scheme; .rkt -> racket).
  # Start Neovim from inside `nix develop ~/dotfiles#sicp`. PLTUSERHOME keeps
  # `#lang sicp` isolated from global Racket state; run
  # `raco pkg install --auto sicp` once inside the shell.
  sicp = pkgs.mkShellNoCC {
    name = "sicp";
    packages = with pkgs; [
      mitscheme
      racket
    ];
    shellHook = ''
      case "''${XDG_DATA_HOME:-}" in
        /*) _sicp_data_home="$XDG_DATA_HOME" ;;
        *) _sicp_data_home="$HOME/.local/share" ;;
      esac
      export PLTUSERHOME="$_sicp_data_home/racket-sicp"
      unset _sicp_data_home
    '';
  };

  # Windows PE/PDB inspection, symbolication, minidump debugging, and cross-build.
  # mkShell keeps native $CC/$CXX for host build scripts (e.g. cargo-xwin).
  # On generic Linux, run GUI Wine programs through the profile's `nixGLMesa`.
  windows = pkgs.mkShell {
    name = "windows";
    packages = with pkgs; [
      cabextract
      cargo-xwin
      lld
      lldb
      llvm
      msitools
      osslsigncode
      pev
      pkgsCross.mingw-ucrt-x86_64.buildPackages.gcc
      (python3.withPackages (ps: [
        ps.lief
        ps.pefile
      ]))
      symbolicator
      wineWow64Packages.stable
      winetricks
      xwin
    ];
    shellHook = ''
      # Isolate WoW64 Wine state from the daily profile's default ~/.wine prefix.
      # Wine rejects relative WINEPREFIX values, so ignore non-absolute XDG_DATA_HOME.
      case "''${XDG_DATA_HOME:-}" in
        /*) _win_data_home="$XDG_DATA_HOME" ;;
        *) _win_data_home="$HOME/.local/share" ;;
      esac
      export WINEPREFIX="$_win_data_home/wine-windows-devshell"
      unset _win_data_home
    '';
  };

  # CLI binary analysis and reverse engineering alongside Home Manager's Ghidra.
  reversing = pkgs.mkShellNoCC {
    name = "reversing";
    packages = with pkgs; [
      binwalk
      checksec
      gdb
      gef
      (python3.withPackages (ps: [
        ps.angr
        ps.capstone
        ps.lief
        ps.pefile
        ps.pwntools
      ]))
      radare2
      rizin
      upx
    ];
  };

  # MIT 6.1810 xv6 RISC-V OS labs. mkShell provides host gcc for mkfs.
  xv6 = pkgs.mkShell {
    name = "xv6";
    packages = with pkgs; [
      gnumake
      perl
      pkgsCross.riscv64-embedded.buildPackages.gcc
      pkgsCross.riscv64-embedded.buildPackages.gdb
      qemu
    ];
  };

  # Game Boy assembly and emulation. On generic Linux, launch GUI emulators
  # through the profile's `nixGLMesa` script.
  gameboy = pkgs.mkShellNoCC {
    name = "gameboy";
    packages = with pkgs; [
      mgba
      rgbds
      sameboy
    ];
  };

  # Chess engine analysis and PGN study.
  chess = pkgs.mkShellNoCC {
    name = "chess";
    packages = with pkgs; [
      gnuchess
      (python3.withPackages (ps: [
        ps.chess
      ]))
      stockfish
    ];
  };

  # Music theory engraving, MIDI playback, and audio tempo/pitch practice.
  music = pkgs.mkShellNoCC {
    name = "music";
    packages = with pkgs; [
      abcmidi
      fluidsynth
      lilypond
      sox
    ];
  };
}
