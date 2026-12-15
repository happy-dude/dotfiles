{
  src,
  libghostty-vt,
}: _: prev: {
  kwi = (prev.kwi.override {inherit libghostty-vt;}).overrideAttrs (old: {
    inherit src;
    version = "0-unstable-${src.shortRev}";
    meta = old.meta // {changelog = "https://invent.kde.org/utilities/kwi/-/commits/${src.rev}";};
  });
}
