{
  src,
  ghostty,
}: final: prev: let
  # Build Ghostty's libghostty-vt against this flake's pkgs instead of reading
  # ghostty.packages.${system}.libghostty-vt, avoiding a second nixpkgs import.
  # Mirrors ghostty/flake.nix `libghostty-vt-releasefast` (mkPkgArgs "fast");
  # recheck when updating the ghostty input.
  libghostty-vt = final.callPackage "${ghostty}/nix/libghostty-vt.nix" {
    optimize = "fast";
    revision = ghostty.shortRev or ghostty.dirtyShortRev or "dirty";
  };
in {
  kwi = (prev.kwi.override {inherit libghostty-vt;}).overrideAttrs (old: {
    inherit src;
    version = "0-unstable-${src.shortRev}";
    meta = old.meta // {changelog = "https://invent.kde.org/utilities/kwi/-/commits/${src.rev}";};
  });
}
